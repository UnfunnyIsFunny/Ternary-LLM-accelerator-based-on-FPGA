package gemmacc.src

import gemmacc.src.PingPongBuffer
import gemmacc.src.PE
import gemmacc.sim._
import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axilite.AxiLite4SlaveFactory
import gemmacc.{SystemConfig, OpCodes, Decode}

class GlobalController(val conf: SystemConfig, val opcodes: OpCodes) extends Component with ISAController {

  def safeLog2Up(value: Int): Int = Math.max(1, log2Up(value))

  // Use the shared IO bundle
  val io = GlobalIO(conf)

  // CONFIG AND CONSTANTS
  val NUM_CHANNELS = conf.NUM_CHANNELS
  val K_TILE = conf.K_TILE
  val N_TILE = conf.N_TILE
  val M_TILE = conf.M_TILE
  val BUS_WIDTH = conf.BUS_WIDTH
  val INST_WIDTH = conf.INST_WIDTH
  val NUM_PE = conf.NUM_PE
  val INST_COUNT = conf.INST_COUNT
  val dataWidth = conf.BUS_WIDTH
  val INSTRUCTIONS_PER_FETCH = conf.BUS_WIDTH / conf.INST_WIDTH
  val NUM_VARS = 16 
  
  val TOTAL_INSTR_BEATS = (conf.INST_COUNT * conf.INST_WIDTH + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH
  val TILE_BYTES_X = (M_TILE * K_TILE * conf.XdataBits) / 8
  val TILE_BYTES_W = (K_TILE * N_TILE * conf.WdataBits) / 8
  val TILE_BYTES_Y = (M_TILE * N_TILE * conf.YdataBits) / 8

  val BEATS_X = Math.max(1, TILE_BYTES_X / (conf.BUS_WIDTH / 8))
  val BEATS_W = Math.max(1, TILE_BYTES_W / (conf.BUS_WIDTH / 8))
  val BEATS_Y = Math.max(1, TILE_BYTES_Y / (conf.BUS_WIDTH / 8))
  
  val req_cnt = Counter(NUM_CHANNELS)

  // AXI-Lite slave & ctrl registers
  val ctrl = new AxiLite4SlaveFactory(io.axi_ctrl, useWriteStrobes = true)
  val ap_start = ctrl.createReadAndWrite(Bool(), address = 0x00, bitOffset = 0) init (False)
  val ap_done = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 1) init (False)
  val ap_idle = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 2)
  val reg_M = ctrl.createReadAndWrite(UInt(64 bits), address = 0x30, bitOffset = 0) init (0)
  val reg_N = ctrl.createReadAndWrite(UInt(64 bits), address = 0x38, bitOffset = 0) init (0)
  val reg_K = ctrl.createReadAndWrite(UInt(64 bits), address = 0x40, bitOffset = 0) init (0)
  val hbmBaseAddressX_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x10, bitOffset = 0) init (0)
  val hbmBaseAddressW_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x18, bitOffset = 0) init (0)
  val hbmBaseAddressY_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x20, bitOffset = 0) init (0)
  val hbmInstrAddress = ctrl.createReadAndWrite(UInt(48 bits), address = 0x28, bitOffset = 0) init (0)
  val TOTAL_INSTR_COUNT = ctrl.createReadAndWrite(UInt(32 bits), address = 0x70, bitOffset = 0) init (0)

  val CURRENT_INSTR_BEATS = (TOTAL_INSTR_COUNT * conf.INST_WIDTH + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH

  // Local buffers
  val ppBuf = new PingPongBuffer(conf)
  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = conf.INST_COUNT)
  val varBank = Vec(Reg(UInt(32 bits)) init (0), NUM_VARS)

  // Global counters
  val pc = Counter(conf.INST_COUNT)
  val cnt_instr_beats = Counter(TOTAL_INSTR_BEATS + 1)
  val writeIdx = Counter(INSTRUCTIONS_PER_FETCH)
  val cnt_load_beats = Counter(Math.max(BEATS_X, BEATS_W) + 1)
  val cnt_store_beats = Counter(BEATS_Y + 1)
  val instrCmdSent = Reg(Bool()) init (False)
  val aw_fired = RegInit(False)
  val w_fired = RegInit(False)
  val cq_fired = RegInit(False)

  val active_read_base_addr = Reg(UInt(conf.axiConfig.addressWidth bits)) init (0)
  val active_write_base_addr = Reg(UInt(conf.axiConfig.addressWidth bits)) init (0)
  
  // Pipeline registers
  val tile_idx_X_reg = Reg(UInt(32 bits)) init (0)
  val tile_idx_W_reg = Reg(UInt(32 bits)) init (0)
  val tile_idx_Y_reg = Reg(UInt(32 bits)) init (0)
  val pe_send_mode = Reg(UInt(2 bits)) init (conf.PE_SINGLE)
  val loadReg = Reg(Bits(Math.max(TILE_BYTES_X, TILE_BYTES_W) * 8 bits))

  val loadRegW = Vec.fill(NUM_CHANNELS)(Reg(Bits(conf.W_TILE_SIZE bits)))
  val channel_beat_cnt = Array.fill(NUM_CHANNELS)(Counter(BEATS_W))

  // Instruction Fetch & Decode Pipeline
  val axiReadData = Reg(Bits(conf.BUS_WIDTH bits))
  val rawUnpackedValuesInst = axiReadData.as(Vec(Bits(conf.INST_WIDTH bits), INSTRUCTIONS_PER_FETCH))
  val instWriteEnable = Bool()
  val instWriteData = Bits(INST_WIDTH bits)
  val instWriteAddr = Reg(UInt(32 bits)) init (0)

  instWriteEnable := False
  instWriteData := EndiannessSwap(rawUnpackedValuesInst(writeIdx.value))

  instBuf.write(
    address = instWriteAddr.resize(safeLog2Up(conf.INST_COUNT) bits),
    data = instWriteData,
    enable = instWriteEnable
  )

  val rawInst = instBuf.readSync(pc)
  val rawInst_pipe = RegNext(rawInst)
  val currInst = RegNext(rawInst_pipe)
  val decodedInst = Decode(currInst)(conf)
  val matrixType = decodedInst.arg5
  val isX = matrixType === conf.X
  val row_index = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))
  val col_index = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))

  // Dataflow and tiling
  val readTarget = Bool() // when false, we read from ping, when true we read from pong
  val writeTarget = Bool() // when false, we write to ping, when true we write to pong
  val resultReg = Reg(Bits(conf.Y_TILE_SIZE bits))
  val writeAddress = UInt(log2Up(conf.NUM_TILES) bits)
  val writeAddressY = UInt(log2Up(conf.NUM_TILES_Y) bits)
  val writeEnableY = Bool()

  writeAddressY := 0
  writeEnableY := False
  writeAddress := decodedInst.arg2.asUInt.resize(writeAddress.getWidth)
  readTarget := ppBuf.io.readTarget
  writeTarget := ppBuf.io.writeTarget

  val total_tiles = decodedInst.arg1.asUInt.resize(32) 
  val total_bytes = (total_tiles * U(TILE_BYTES_W)).resized
    // pp Buffer i/o, 
  val w_word = Bits((K_TILE * N_TILE * conf.WdataBits) bits)
  val x_word = Bits((M_TILE * K_TILE * conf.XdataBits) bits)
  val y_word = Bits((M_TILE * N_TILE * conf.YdataBits) bits)

  // Multiplexing PP Buffer Outputs
  when(!readTarget) {
    w_word := ppBuf.io.readDataW1
    x_word := ppBuf.io.readDataX1
    y_word := ppBuf.io.readDataY1
  } otherwise {
    w_word := ppBuf.io.readDataW2
    x_word := ppBuf.io.readDataX2
    y_word := ppBuf.io.readDataY2
  }
    // tiles loaded from pp buf
  val x_flat = x_word.subdivideIn(conf.XdataBits bits).map(_.asUInt)
  val w_flat = w_word.subdivideIn(conf.WdataBits bits).map(_.asUInt)
  val x_tile = Vec(for (m <- 0 until M_TILE) yield { Vec(for (k <- 0 until K_TILE) yield x_flat(m * K_TILE + k)) })
  val w_tile = Vec(for (k <- 0 until K_TILE) yield { Vec(for (n <- 0 until N_TILE) yield w_flat(k * N_TILE + n)) })
  
  // PP Buffer wiring
  ppBuf.io.start := ap_start
  ppBuf.io.writeAddress := decodedInst.arg2.asUInt.resize(ppBuf.io.writeAddress.getWidth)
  ppBuf.io.writeAddressY := writeAddressY
  ppBuf.io.writeDataY := resultReg
  ppBuf.io.dataIn.valid := False
  ppBuf.io.dataIn.payload := loadReg.resized
  ppBuf.io.readAddressY := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth)
  ppBuf.io.writeEnableY1 := writeEnableY && !writeTarget
  ppBuf.io.writeEnableY2 := writeEnableY && writeTarget

  val dist_base_X = UInt(log2Up(conf.NUM_TILES) bits)
  val dist_base_W = UInt(log2Up(conf.NUM_TILES) bits)
  
  // Provide default assignments to prevent latch inference
  dist_base_X := 0
  dist_base_W := 0

  val start_PE_fsm = RegInit(False)
  start_PE_fsm := False

  val mul_X_reg = Reg(UInt(32 bits)) init (0)
  val mul_W_reg = Reg(UInt(32 bits)) init (0)
  val mul_Y_reg = Reg(UInt(32 bits)) init (0)
  val saved_col_val = Reg(UInt(32 bits)) init (0)
  
  val multi_channel_beats = Array.fill(NUM_CHANNELS)(Counter(Math.max(BEATS_X, BEATS_W) * conf.NUM_TILES + 1))

  // FSM Control Signals for the Controller
  val clear_pe_cmd = Bool()
  val send_to_acc_cmd = Bool()
  clear_pe_cmd := False
  send_to_acc_cmd := False

  val peArrayCtrl = new PEArrayController(conf)

  ppBuf.io.readDone := peArrayCtrl.io.trigger_readDone

  
  // Wire Inputs for PE controller
  peArrayCtrl.io.ap_start := ap_start
  peArrayCtrl.io.clear_all := clear_pe_cmd
  peArrayCtrl.io.start_accumulate_all := send_to_acc_cmd
  peArrayCtrl.io.start_PE_fsm := start_PE_fsm
  peArrayCtrl.io.x_tile := x_tile
  peArrayCtrl.io.w_tile := w_tile
  peArrayCtrl.io.row_index := row_index
  peArrayCtrl.io.dist_base_X := dist_base_X
  peArrayCtrl.io.dist_base_W := dist_base_W

  // Wire Outputs from PE Controller
  val all_array_computeDone = peArrayCtrl.io.all_array_computeDone
  val all_pipelined_accum_done = peArrayCtrl.io.all_pipelined_accum_done
  val PE_fsm_busy = peArrayCtrl.io.PE_fsm_busy
  val dist_force_read_addr = peArrayCtrl.io.dist_force_read_addr
  val final_readback_bus = peArrayCtrl.io.final_readback_bus

  peArrayCtrl.io.default_read_addr := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth)


  ppBuf.io.readAddress := peArrayCtrl.io.final_ppbuf_read_addr

  ppBuf.io.dataType := decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth)

  // init ISA controller expliclity so JVM doesnt complain
  initISAController
}