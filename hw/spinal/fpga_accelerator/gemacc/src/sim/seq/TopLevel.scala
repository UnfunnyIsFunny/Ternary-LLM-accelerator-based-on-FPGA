package gemacc.src.sim.seq

import scala.sys.process._
import gemacc.src.sim.seq.PingPongBuffer
import gemacc.src.sim.seq.PE
import gemacc.src.sim.seq.Params
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._
import scala.util.control.Breaks._
import scala.util.Random
import java.io.PrintWriter
import java.io.File
import java.io.{BufferedInputStream, DataInputStream, FileInputStream}
import scala.util.Using
import java.io.BufferedOutputStream
import java.io.FileOutputStream
import java.io.DataOutputStream
import spinal.lib.bus.amba4.axi._
import spinal.lib.bus.amba4.axilite._

class TopLevel(conf: SystemConfig) extends Component {
  def safeLog2Up(value: Int): Int = Math.max(1, log2Up(value))

  val K_TILE = conf.K_TILE
  val N_TILE = conf.N_TILE
  val M_TILE = conf.M_TILE
  val BUS_WIDTH = conf.BUS_WIDTH
  val INST_WIDTH = conf.INST_WIDTH
  val NUM_PE = conf.NUM_PE

  val dataWidth = conf.streamWidth         
  val bytesPerBeat = dataWidth / 8  
  
  val resultReg     = Reg(Bits(conf.Y_TILE_SIZE bits))
  val writeAddress = UInt(log2Up(conf.NUM_TILES) bits) 
  val writeAddressY = UInt(log2Up(conf.NUM_TILES_Y) bits)
  writeAddressY := 0 // Default fallback value
  
  
  val INST_COUNT = conf.INST_COUNT

  val hbmAxiConfig = Axi4Config(
      addressWidth = 48,  // Adjust to your needs
      dataWidth    = 512, // 512-bit bus as you mentioned earlier
      idWidth      = 4,
      useId        = true,
      useRegion    = false,
      useBurst     = true,
      useLock      = false,
      useCache     = false,
      useSize      = true,
      useQos       = false,
      useLen       = true,
      useLast      = true,
      useResp      = true,
      useProt      = false,
      useStrb      = true
  )

  
  val io = new Bundle {
    //val hbmInstrAddress = in UInt(48 bits)
    
    //val hbmBaseAddressX = in UInt(48 bits)
    //val hbmBaseAddressW = in UInt(48 bits)
    //val hbmBaseAddressY = in UInt(48 bits)
    //val instWriteAddr = in UInt(safeLog2Up(INST_COUNT) bits)
    //val writeDone = out Bool()
    //val error = out Bool()
    val s_axi_control = slave(AxiLite4(AxiLite4Config(addressWidth = 12, dataWidth = 32)))
    val axi_x0 = master(Axi4(hbmAxiConfig))
    val axi_x1 = master(Axi4(hbmAxiConfig))
    val axi_w0 = master(Axi4(hbmAxiConfig))
    val axi_w1 = master(Axi4(hbmAxiConfig))
    val axi_y  = master(Axi4(hbmAxiConfig))
  }

  //val tile = new TilePEIO(conf)
  val ctrl = new AxiLite4SlaveFactory(io.s_axi_control)
  val readTarget = Bool()
  val writeTarget = Bool()
  val x = Vec(Vec(UInt(8 bits), K_TILE), M_TILE)
  val w = Vec(Vec(UInt(8 bits), N_TILE), K_TILE)
  val reachedWait = Bool()
  val reachedLoad = Bool()
  val hbmReadAddress = UInt(48 bits)
  val instWriteEnable = Bool()
  val instWriteData = Bits(INST_WIDTH bits)
  val fetchCmd_payload = UInt(48 bits)
  instWriteEnable := False
  //io.error := False
  val fetch_x0 = InstrFetch(dataWidth = dataWidth)
  val fetch_x1 = InstrFetch(dataWidth = dataWidth)
  val fetch_w0 = InstrFetch(dataWidth = dataWidth)
  val fetch_w1 = InstrFetch(dataWidth = dataWidth)
  val fetch_y  = InstrFetch(dataWidth = dataWidth)
  fetch_x0.io.axiBus >> io.axi_x0
  fetch_x1.io.axiBus >> io.axi_x1
  fetch_w0.io.axiBus >> io.axi_w0
  fetch_w1.io.axiBus >> io.axi_w1
  fetch_y.io.axiBus  >> io.axi_y
  val allFetchers = Seq(fetch_x0, fetch_x1, fetch_w0, fetch_w1, fetch_y)

  allFetchers.foreach { f =>
    f.io.fetchCmd.valid := False
    f.io.fetchCmd.payload := 0
    f.io.storeCmd.valid := False
    f.io.storeCmd.payload.address := 0
    f.io.storeCmd.payload.data := 0
    f.io.storeCmd.payload.strb := 0
  }

  val activeFetchCmdValid   = Bool()
  val activeFetchCmdPayload = UInt(48 bits)
  val activeFetchCmdFire    = Bool()
  val activeFetchRspValid   = Bool()
  val activeFetchRspPayload = Bits(conf.BUS_WIDTH bits)

  activeFetchCmdValid   := False
  activeFetchCmdPayload := 0
  activeFetchCmdFire    := False
  activeFetchRspValid   := False
  activeFetchRspPayload := 0

  val ap_start = ctrl.createReadAndWrite(Bool(), address = 0x00, bitOffset = 0)
  val ap_done  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 1)
  val ap_idle  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 2)

 
  val hbmInstrAddress = Reg(UInt(48 bits))
  
  //val hbmWriteAddress = Reg(UInt(48 bits))
  val hbmWriteAddress = UInt(48 bits)
  //fetch.io.storeCmd.payload.address := hbmWriteAddress


 

  //tile.outputData.ready := True
  //tile.outputData.valid := False
  //tile.outputData.payload := resultReg
  //tile.outputRow := 0
  //tile.outputCol := 0
  //tile.outputNum := 0
  //tile.compStart := False
  //tile.compEnd := False
  //tile.inputData.ready := True

  //io.writeDone := False
  //io.startAccumulate := False

  val axiReadData = Reg(Bits(conf.BUS_WIDTH bits)) // Incoming from HBM


  val INSTRUCTIONS_PER_FETCH = conf.BUS_WIDTH / conf.INST_WIDTH
  val TOTAL_INSTR_BEATS = (conf.INST_COUNT*conf.INST_WIDTH + conf.BUS_WIDTH -1 ) / conf.BUS_WIDTH // round up
  // need to know whether little/big endian for this
 
  val rawUnpackedValuesInst = axiReadData.as(Vec(Bits(conf.INST_WIDTH bits), INSTRUCTIONS_PER_FETCH))
  //val unpackedValuesInst = Vec(Bits(conf.INST_WIDTH bits), conf.BUS_WIDTH / conf.INST_WIDTH)
  // for (i <- 0 until (INSTRUCTIONS_PER_FETCH)) { // ensure big endian like in python
  //   unpackedValuesInst(i) := EndiannessSwap(rawUnpackedValuesInst(i))
  // }
  //val nextInst = Reg(Bits(conf.INST_WIDTH bits))
  val ppBuf = new PingPongBuffer(conf)

  ppBuf.io.readDone := False
  //val tileTree = new TileTree(N_TILE=N_TILE, M_TILE=M_TILE, NUM_PE=NUM_PE)

  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = conf.INST_COUNT)
  val instWriteAddr = Reg(UInt(32 bits)) init(0)

  instBuf.write(address = instWriteAddr.resize(safeLog2Up(conf.INST_COUNT) bits), data = instWriteData , enable = instWriteEnable)
  val pc = Counter(conf.INST_COUNT) // program counter 
  val cnt_instr_beats = Reg(UInt(32 bits)) init(0)
  val writeIdx = Reg(UInt(safeLog2Up(INSTRUCTIONS_PER_FETCH) bits)) init(0) // for writing instruction to buffer

  val rawInst = instBuf.readSync(pc)

  val currInst = RegNext(rawInst)
  //val currInst = Reg(Bits(INST_WIDTH bits))
  //currInst := instBuf.readSync(pc)

  val decodedInst = Decode(currInst)(conf) //Decode is from Config 
  writeAddress := decodedInst.arg2.asUInt.resize(writeAddress.getWidth)
  ppBuf.io.writeAddress := decodedInst.arg2.asUInt.resize(ppBuf.io.writeAddress.getWidth)
  ppBuf.io.dataType := decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth)

  val matrixType = decodedInst.arg5 // used only for certain operations
  val isX = matrixType === conf.X

  val hbmBaseAddressX_reg = Reg(UInt(48 bits)) init(0)
  val hbmBaseAddressW_reg = Reg(UInt(48 bits)) init(0)
  val hbmBaseAddressY_reg = Reg(UInt(48 bits)) init(0)


  val use_x0 = isX && (decodedInst.arg3.asUInt < (NUM_PE / 2))
  val use_x1 = isX && (decodedInst.arg3.asUInt >= (NUM_PE / 2))
  val use_w0 = !isX && (decodedInst.arg4.asUInt < (NUM_PE / 2))
  val use_w1 = !isX && (decodedInst.arg4.asUInt >= (NUM_PE / 2))

  val hbmBaseAddressX_64 = Reg(UInt(64 bits)) init(0)
  val hbmBaseAddressW_64 = Reg(UInt(64 bits)) init(0)
  val hbmBaseAddressY_64 = Reg(UInt(64 bits)) init(0)
  val hbmInstrAddress_64 = Reg(UInt(64 bits)) init(0)

 
  ctrl.readAndWrite(hbmBaseAddressX_64(31 downto 0),  address = 0x10)
  ctrl.readAndWrite(hbmBaseAddressX_64(63 downto 32), address = 0x14)

  ctrl.readAndWrite(hbmBaseAddressW_64(31 downto 0),  address = 0x18)
  ctrl.readAndWrite(hbmBaseAddressW_64(63 downto 32), address = 0x1C)

  ctrl.readAndWrite(hbmBaseAddressY_64(31 downto 0),  address = 0x20)
  ctrl.readAndWrite(hbmBaseAddressY_64(63 downto 32), address = 0x24)

  ctrl.readAndWrite(hbmInstrAddress_64(31 downto 0),  address = 0x28)
  ctrl.readAndWrite(hbmInstrAddress_64(63 downto 32), address = 0x2C)

  hbmInstrAddress := hbmInstrAddress_64.resized
  hbmBaseAddressX_reg := hbmBaseAddressX_64.resized
  hbmBaseAddressW_reg := hbmBaseAddressW_64.resized
  hbmBaseAddressY_reg := hbmBaseAddressY_64.resized

  hbmReadAddress := Mux(isX, hbmBaseAddressX_reg + (decodedInst.arg3.asUInt.resize(48)*conf.K * conf.M_TILE).resize(48) + (decodedInst.arg4.asUInt*conf.K_TILE).resize(48), 
                          hbmBaseAddressW_reg + (decodedInst.arg3.asUInt*conf.N * conf.K_TILE).resize(48) + (decodedInst.arg4.asUInt*conf.N_TILE).resize(48))
  // io.hbmReadAddress := ((decodedInst.arg1 ## U(0, 8 bits)).asUInt.resize(48)) +
  //                    decodedInst.arg3.asUInt.resize(48) 
  //                    decodedInst.arg4.asUInt.resize(48)
  // io.hbmWriteAddress := (
  //   ((decodedInst.arg1 ## U(0, 8 bits)).asUInt.resize(48)) +
  //   (decodedInst.arg3.asUInt.resize(48) * U(conf.YdataBits / 8, 48 bits)).resize(48) +
  //   (decodedInst.arg4.asUInt.resize(48) * U(conf.YdataBits / 8, 48 bits)).resize(48)
  // ).resize(48)
  // store_txt = f"STORE_PP {tile_addr_hbm} {PP_BASE_ADDR_Y+row} {coords_y[y_ptr + row][0]*N*M_TILE} {coords_y[y_ptr + row][1]*N_TILE} Y" 

  hbmWriteAddress := hbmBaseAddressY_reg + ((decodedInst.arg3.asUInt * conf.N * conf.M_TILE) * U(conf.YdataBits / 8, 48 bits)).resize(48) +
                        (decodedInst.arg4.asUInt * conf.N_TILE * U(conf.YdataBits / 8, 48 bits)).resize(48)

  var N = conf.N
  var K = conf.K
  var M = conf.M
  val cnt_N_TILE = Counter(N_TILE)
  val cnt_K_TILE = Counter(K_TILE) 
  val cnt_M_TILE = Counter(M_TILE)
    
  val cnt_BEATS_X = Counter(Math.max(2, conf.BEATS_PER_TILE_X))
  val cnt_BEATS_W = Counter(Math.max(2, conf.BEATS_PER_TILE_W))
  val cnt_BEATS_Y = Counter(Math.max(2, conf.BEATS_PER_TILE_Y)) //prevent 0 bit counter



  val cnt_buf = Reg(UInt(safeLog2Up(conf.numTiles) bits)) init(0)
  //val local_cnt_buf = Reg(UInt(safeLog2Up(bufSize)+1 bits)) init(0)
  cnt_buf.simPublic()

  val bufferDrained = Bool()
  bufferDrained := cnt_buf === conf.numTiles-1

  ppBuf.io.start := ap_start

  val firstRun = Reg(Bool()) init(True)

  //val dataIn_payload = Reg(Bits(conf.X_TILE_SIZE bits))
  //ppBuf.io.dataIn.payload := dataIn_payload
  //ppBuf.io.dataIn << tile.inputData 

  //io.enable := False
  
  //val matmulFinished = Bool()
  //matmulFinished := cnt_K.willOverflowIfInc && cnt_N.willOverflowIfInc && cnt_M.willOverflowIfInc

  //val accumulateDone = tileTree.io.accumulateDone

  val dataStreamedToPE = RegInit(False) 
  dataStreamedToPE.simPublic()

  val dataWasReady = RegInit(False) 
  dataWasReady.simPublic()

  readTarget := ppBuf.io.readTarget
  writeTarget := ppBuf.io.writeTarget

  val writeData = resultReg
  resultReg.simPublic()

  val w_word = Bits((K_TILE * N_TILE * conf.WdataBits) bits)
  val x_word = Bits((M_TILE * K_TILE * conf.XdataBits) bits)
  val y_word = Bits((M_TILE * N_TILE * conf.YdataBits) bits)
  ppBuf.io.writeAddressY := writeAddressY
  ppBuf.io.writeDataY    := resultReg

  //ppBuf.io.dataIn.payload := axiReadData
  //ppBuf.writeAddress := decodedInst.arg2.asUInt // used only for load_pp and store_pp (commented out - not a valid port)
  ppBuf.io.dataIn.valid := False
  ppBuf.io.readAddress := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth) 
  ppBuf.io.readAddressY := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth)

  val target_row = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))
  val target_col = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))


  //ppBuf.io.readDone := False // this will be replaced
  //tileTree.io.startAccumulate := io.startAccumulate

  when(!readTarget) {
      w_word := ppBuf.io.readDataW1
      x_word := ppBuf.io.readDataX1
      y_word := ppBuf.io.readDataY1
  } otherwise {
      w_word := ppBuf.io.readDataW2
      x_word := ppBuf.io.readDataX2
      y_word := ppBuf.io.readDataY2
  }
  //fetch.io.storeCmd.payload.data := (y_word).resize(conf.BUS_WIDTH)

  val x_flat = x_word.subdivideIn(8 bits).map(_.asUInt)
  val w_flat = w_word.subdivideIn(8 bits).map(_.asUInt)

  val x_tile = Vec(
    for(m <- 0 until M_TILE) yield {
      Vec(
        for(k <- 0 until K_TILE) yield x_flat(m * K_TILE + k)
      )
    } 
  )
  val w_tile = Vec(
    for(k <- 0 until K_TILE) yield {
      Vec(
        for(n <- 0 until N_TILE) yield w_flat(k * N_TILE + n)
      )
    }
  )

  w := w_tile
  x := x_tile
  val peArray = Array.ofDim[PE](NUM_PE, NUM_PE)  
  //val syncPE = Array.ofDim[Bool](NUM_PE, NUM_PE)
  val startAccumulate = Vec(Bool(), NUM_PE)  
  val stream_X_column = Vec(Bool(), NUM_PE)  
  stream_X_column.foreach(_ := False)

  val streamW_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  streamW_cmds.foreach(_.foreach(_ := False))

  val clear_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  clear_cmds.foreach(_.foreach(_ := False))




  val array_computeDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_accumulateDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)

  // Grab the accumulateDone signal from the last PE in every row and register it
  val pipelined_accum_done = Vec(
    for (row <- 0 until NUM_PE) yield {
      RegNext(array_accumulateDone(row)(NUM_PE - 1), init = False)
    }
  )
  //val streamX_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  //streamX_cmds.foreach(_.foreach(_ := False))

  val w_tile_tree = Vec(for(row <- 0 until NUM_PE) yield RegNext(w_tile))
  //val x_tile_tree = Vec(for(col <- 0 until NUM_PE) yield RegNext(x_tile))
  val enable_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  enable_cmds.foreach(_.foreach(_ := False))
  // square PE matrix init, may be rectangular 
  for (i <- 0 until NUM_PE){
    peArray(i) = new Array[PE](NUM_PE)
    //syncPE(i) = new Array[Bool](NUM_PE)
    startAccumulate(i) := False
    for (j <- 0 until NUM_PE){
      val isLast = (j == NUM_PE - 1)
      val PE_j = new PE(
        isAccumulator = true, 
        inputWidthX = conf.XdataBits, 
        inputWidthW = conf.WdataBits, 
        accumWidth = conf.YdataBits, 
        conf = conf
      )
      PE_j.io.x_tile.simPublic()
     //PE_j.io.w_tile := w_tile
      PE_j.io.w_tile.simPublic()


      PE_j.io.enable := enable_cmds(i)(j)
      PE_j.io.enable.simPublic()
      PE_j.io.streamW := RegNext(streamW_cmds(i)(j), init = False)
        //PE_j.io.enable := syncPE(i)(j)
      PE_j.io.clear := clear_cmds(i)(j) || ap_start

      PE_j.io.w_tile := w_tile_tree(i)
      
      array_computeDone(i)(j) := PE_j.io.computeDone
      array_accumulateDone(i)(j) := PE_j.io.accumulateDone
    
      
      if(i==0){
        PE_j.io.x_tile := x_tile
        PE_j.io.streamX := stream_X_column(j)

        

      } else{
        
        PE_j.io.x_tile := peArray(i-1)(j).io.x_out
        PE_j.io.streamX := peArray(i-1)(j).io.streamX_out
      }
      if(j==0){
        PE_j.io.accumTile.clearAll()
        PE_j.io.accumulate := startAccumulate(i)

      } else{
        PE_j.io.accumTile := peArray(i)(j-1).io.outputTile
        PE_j.io.accumulate := peArray(i)(j-1).io.accumulateDone
        
      }
      PE_j.io.accumTile.simPublic()
      PE_j.io.outputTile.simPublic()
      peArray(i)(j) = PE_j
    }
  }

  // we simplify by only checking the output of the last pe in a row.

  /* val peSignals = Vec(
    for (row <- 0 until NUM_PE) yield {
      Vec(
        for (col <- 0 until NUM_PE) yield {
          peArray(row)(col).io
        }
      )
    }
    ) */


  //tileTree.io.tileOutputs := Vec(peArray.map(_.io.outputTile))

  
  //val stream = Vec(peArray.map(_.io.stream))
    //stream.foreach(_ := False)
  val BYTES_PER_Y_ELEMENT = conf.YdataBits / 8
  val BEATS_PER_TILE_ROW = (conf.N_TILE * conf.YdataBits + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH
  val PARENT_ROW_STRIDE   = conf.N * BYTES_PER_Y_ELEMENT 

  // The 2D Counters
  val cnt_y_row = Counter(conf.M_TILE)
  val cnt_y_col = Counter(Math.max(1, BEATS_PER_TILE_ROW))

  // We keep these to track overall completion and slice y_word

  //val unpackedValuesW = fetch.io.fetchRsp.payload.as(Vec(Bits(conf.W_TILE_SIZE bits), conf.BUS_WIDTH / conf.W_TILE_SIZE))
  //val unpackedValuesX = fetch.io.fetchRsp.payload.as(Vec(Bits(conf.X_TILE_SIZE bits), conf.BUS_WIDTH / conf.X_TILE_SIZE))
  //ppBuf.io.dataIn.payload := Mux(
  //  matrixType === conf.X, 
  //  unpackedValuesX(0), 
  //  unpackedValuesW(0)
  //)


    // Constants for 2D Memory Striding
  val BYTES_PER_X_ELEMENT = conf.XdataBits / 8
  val BYTES_PER_W_ELEMENT = conf.WdataBits / 8

  val BEATS_PER_X_ROW = (conf.K_TILE * conf.XdataBits) / conf.BUS_WIDTH
  val BEATS_PER_W_ROW = (conf.N_TILE * conf.WdataBits) / conf.BUS_WIDTH

  val PARENT_ROW_STRIDE_X = conf.K * BYTES_PER_X_ELEMENT
  val PARENT_ROW_STRIDE_W = conf.N * BYTES_PER_W_ELEMENT

  // Unified 2D Load Counters
  val cnt_load_cmds = Reg(UInt(32 bits)) init(0)
  val cnt_load_rsps = Reg(UInt(32 bits)) init(0)
  val cnt_load_row  = Reg(UInt(32 bits)) init(0)
  val cnt_load_col  = Reg(UInt(32 bits)) init(0)

  val validBytesY = (conf.N_TILE * conf.YdataBits) / 8

  val maskValue = (BigInt(1) << validBytesY) - 1

  //fetch.io.storeCmd.payload.strb := B(maskValue, (conf.BUS_WIDTH / 8) bits)
  val pe_send_mode = Reg(UInt(2 bits)) init(conf.PE_SINGLE)

  val array_outputs = Vec(Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE), NUM_PE)

  for (row <- 0 until NUM_PE) {
    for (col <- 0 until NUM_PE) {
      // Statically wire each PE's output tile to the matrix wire array
      array_outputs(row)(col) := peArray(row)(col).io.outputTile.asBits
    }
  }

  
  val instrCmdSent = Reg(Bool()) init(False)

  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val LOAD_INSTR = new State
    val WAIT_READ_INSTR = new State
    val WRITE_INSTR = new State
    val LOAD = new State
    val CLEAR = new State
    val STORE = new State
    val START = new State
    val FETCH = new State
    val WAIT_FETCH = new State
    val DECODE = new State
    val DISTRIBUTE = new State
    val WAIT_DISTRIBUTE = new State
    val SYNC_PE = new State
    val SYNC_PE_ROW = new State
    val WAIT_PE = new State
    val START_ACCUM = new State
    val WAIT_ACCUM = new State
    //val DRAIN_Y = new State
    val READ_REQUEST = new State
    val READ_CAPTURE = new State
    //val FLUSH_Y = new State
    val NEXT = new State
    val DONE = new State
    //val ERROR = new State

  //hbmInstrAddress := io.hbmInstrAddress
  fetchCmd_payload := hbmInstrAddress + (cnt_instr_beats * (conf.BUS_WIDTH / 8))
  instWriteData := EndiannessSwap(rawUnpackedValuesInst(writeIdx))

  val cnt_store_cmds = Counter(conf.M_TILE+ 1)
  val cnt_store_rsps = Counter(conf.M_TILE + 1)


  // 8 rows per tile, 64 bits per row (Assuming K_TILE=8, XdataBits=8)
  val ROW_BITS = conf.K_TILE * conf.XdataBits
  val packVec  = Reg(Vec(Bits(ROW_BITS bits), conf.M_TILE))

  ppBuf.io.dataIn.payload := packVec.asBits.resized


  val col_index = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))
  val row_index = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))

  // --- LEVEL 1: Row MUX (Combinational column selection per row) ---
  val selected_col_per_row = Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE)
  for (row <- 0 until NUM_PE) {
    selected_col_per_row(row) := array_outputs(row)(col_index)
  }

  // --- PIPELINE REGISTER LAYER ---
  // Freeze the 8 row selections and the row address for 1 clock cycle
  val row_mux_regs  = RegNext(selected_col_per_row)
  val row_index_reg = RegNext(row_index)

  // --- LEVEL 2: Array MUX (Select the final row from the registers) ---
  val final_readback_bus = row_mux_regs(row_index_reg)


  
    
    IDLE.whenIsActive {
        when(ap_start){ 
          when(!firstRun){
            goto(FETCH)
          }.otherwise {
            firstRun := False
            goto(LOAD_INSTR)
          }
           // we need to provide address after signaling start 
        }
    }
    LOAD_INSTR.onEntry {
      instrCmdSent := False 
    }

    LOAD_INSTR.whenIsActive {
      when(cnt_instr_beats < TOTAL_INSTR_BEATS) {
        activeFetchCmdValid := !instrCmdSent
        activeFetchCmdPayload := hbmInstrAddress + (cnt_instr_beats * (conf.BUS_WIDTH / 8))

        when(activeFetchCmdFire) {
          instrCmdSent := True
        }
        when(activeFetchRspValid) {
          axiReadData := activeFetchRspPayload
          writeIdx := 0 
          goto(WAIT_READ_INSTR)
        }
      } otherwise {
        goto(FETCH) 
      }
    
    }
    WAIT_READ_INSTR.whenIsActive{ //ensure memory read is synchronized 
      goto(WRITE_INSTR)
    }
    WRITE_INSTR.whenIsActive {
      when(instWriteAddr < conf.INST_COUNT){
      instWriteEnable := True
      
      
      instWriteAddr :=  instWriteAddr + 1//cnt_instr_beats + writeIdx 
      }
      writeIdx := writeIdx + 1
      when(writeIdx === (INSTRUCTIONS_PER_FETCH - 1)) {
        cnt_instr_beats := cnt_instr_beats + 1
        
        goto(LOAD_INSTR)
      }
    }

    FETCH.whenIsActive{
      cnt_BEATS_W.clear()
      cnt_BEATS_X.clear()
      cnt_BEATS_Y.clear()
      goto(WAIT_FETCH)
    
    }

    WAIT_FETCH.whenIsActive{
      goto(DECODE)
    }
    DECODE.whenIsActive{
      
  
      switch(decodedInst.opcode) {
        is(0) {
            // Handle NOP
            goto(NEXT)
        }
        is(conf.LOAD_PP) {
          // this might have to be changed if X and W are different sizes
           // write to PP_Buffer
          // extend address by 8 bit to match HBM 48-bit address, then add offset
          //io.hbmReadAddress := (((decodedInst.arg1 ## U(0, 8 bits)).asUInt.resize(48)) + decodedInst.arg3.asUInt.resize(48) + decodedInst.arg4.asUInt.resize(48)).resize(48)
          // we assume row major ordering for the following parts. given the base address, we need to 
          // load each element part of the tile into the pp_buffer.
          //ppBuf.io.start := True
          goto(LOAD)
        }
        is(conf.STORE_PP) {
          //ppBuf.io.readAddressY := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth) // write to PP_Buffer
          // extend address by 8 bit to match HBM 48-bit address, then add offset
     
          goto(STORE)
        }
    
        is(conf.SEND_TO_PE){
          pe_send_mode := conf.PE_SINGLE
          goto(DISTRIBUTE)

        }
        is(conf.SEND_TO_PE_COL){
          pe_send_mode := conf.PE_COL
          goto(DISTRIBUTE)

        }
        is(conf.SEND_TO_PE_ROW){
          pe_send_mode := conf.PE_ROW
          goto(DISTRIBUTE)

        }
        is(conf.GET_FROM_PE){
          goto(READ_REQUEST)
        }
        is(conf.SYNC_PE){
          goto(SYNC_PE)
        }
        is(conf.SYNC_PE_ROW){
          goto(SYNC_PE_ROW)
        }
        is(conf.WAIT_FINISHED){
          goto(WAIT_PE)
        }
        
        is(conf.SEND_TO_ACC){
          goto(START_ACCUM)
        }
        is(conf.WAIT_ACC){
          goto(WAIT_ACCUM)
        }
        is(conf.CLEAR_PE){
          goto(CLEAR)
        }
        is(conf.END){
          goto(DONE)
        }
        default {
          //report(L"CRITICAL ERROR: Garbage opcode ${decodedInst.opcode} detected at PC $pc")
          //simFailure()
        }
      }
    
    

    }
    NEXT.whenIsActive {
      when(pc.value =/= conf.INST_COUNT - 1) {
        pc.increment()
        goto(FETCH) 
      } otherwise {
        goto(DONE)
      }
    }
    CLEAR.whenIsActive {
      clear_cmds.foreach(_.foreach(_ := True))
      
      goto(NEXT)
    }
    LOAD.onEntry {
      cnt_load_cmds := 0
      cnt_load_rsps := 0
    }

    LOAD.whenIsActive {      

      val totalRows = Mux(isX, U(conf.M_TILE, 32 bits), U(conf.K_TILE, 32 bits))
      val rowStride = Mux(isX, U(PARENT_ROW_STRIDE_X, 48 bits), U(PARENT_ROW_STRIDE_W, 48 bits))

      activeFetchCmdValid := (cnt_load_cmds < totalRows)
      val rowOffset = (cnt_load_cmds.resize(48) * rowStride).resize(48)
      activeFetchCmdPayload := hbmReadAddress + rowOffset

      when(activeFetchCmdFire) {
        cnt_load_cmds := cnt_load_cmds + 1
      }

      ppBuf.io.dataIn.valid := False
      ppBuf.io.dataIn.payload := packVec.asBits.resized


      when(activeFetchRspValid) {
        // extract ONLY the valid lower bits 
        packVec(cnt_load_rsps.resized) := activeFetchRspPayload(ROW_BITS - 1 downto 0)
        
        cnt_load_rsps := cnt_load_rsps + 1
      }

    
      when(cnt_load_rsps === totalRows) {
        
        ppBuf.io.dataIn.valid := True 
        
        when(ppBuf.io.dataIn.ready) {
          goto(NEXT)
        }
      }
    }  
    STORE.onEntry {
      // Clear all counters
      cnt_store_cmds.clear()
      cnt_store_rsps.clear()
      cnt_y_row.clear()
      cnt_y_col.clear()
    }

   
  STORE.whenIsActive {
    fetch_y.io.storeCmd.valid := (cnt_store_cmds.value < conf.M_TILE)
    
    // calculate addresses
    val rowOffset = (cnt_y_row.value.resize(48) * U(PARENT_ROW_STRIDE, 48 bits)).resize(48)
    val colOffset = (cnt_y_col.value.resize(48) * U(conf.BUS_WIDTH / 8, 48 bits)).resize(48)
    
    fetch_y.io.storeCmd.payload.address := hbmWriteAddress + rowOffset + colOffset

    // slice the word by ROW_WIDTH (256 bits), NOT BUS_WIDTH
    val bitsPerRow = conf.N_TILE * conf.YdataBits
    val y_chunks = resultReg.subdivideIn(bitsPerRow bits)
    
    // extract the exact row, and PAD it with zeros to 512 bits for the AXI bus
    val current_row_data = y_chunks(cnt_store_cmds.value.resized)
    fetch_y.io.storeCmd.payload.data := current_row_data.resize(conf.BUS_WIDTH) 

    
    // generate the rite Strobe mask so HBM ignores the padded zeros
    val validBytesY = bitsPerRow / 8
    val maskValue = (BigInt(1) << validBytesY) - 1
    fetch_y.io.storeCmd.payload.strb := B(maskValue, (conf.BUS_WIDTH / 8) bits)

    when(fetch_y.io.storeCmd.fire) { 
      cnt_store_cmds.increment()
      cnt_y_col.increment()
      
      when(cnt_y_col.willOverflowIfInc) {
          cnt_y_row.increment()
      }
    }

    when(fetch_y.io.storeRsp.valid) {
      cnt_store_rsps.increment()
    }

    when(cnt_store_rsps.value === conf.M_TILE) {
      goto(NEXT)
  }
}
    DISTRIBUTE.whenIsActive {
      // Just wait one cycle for the data to bbe sync
      goto(WAIT_DISTRIBUTE)
    }

    WAIT_DISTRIBUTE.whenIsActive {
      
      when(decodedInst.arg5.asUInt === conf.X){
        switch(pe_send_mode){
          is(conf.PE_SINGLE){
            //peSignals(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))).x_tile := io.x
            //peSignals(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))).streamX := True
          }
          is(conf.PE_COL){
              stream_X_column(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True
          }
          is(conf.PE_ROW){

          }
        }
      }
      .elsewhen(decodedInst.arg5.asUInt === conf.W){
        switch(pe_send_mode){
          is(conf.PE_SINGLE){
            //peSignals(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))).w_tile := io.w
            //peSignals(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))).streamW := True
            streamW_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True
          }
          is(conf.PE_COL){

          }
          is(conf.PE_ROW){
            
          }
        }
      }
      ppBuf.io.readDone := True
      goto(NEXT)
    }

    SYNC_PE.whenIsActive{
      enable_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True
      //tile.compStart := True 
      goto(NEXT)

    }

    SYNC_PE_ROW.whenIsActive{
      for(col <- 0 until NUM_PE){
      enable_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(col) := True
      }
      //tile.compStart := True 
      goto(NEXT)

    }

    WAIT_PE.whenIsActive{
        //io.enable := True
    

      when(array_computeDone(target_row)(target_col)) {
        goto(NEXT)
      }
    }
    START_ACCUM.whenIsActive{
      startAccumulate(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))) := True
      goto(NEXT)
    }

    WAIT_ACCUM.whenIsActive{
      val target_row = decodedInst.arg1.asUInt.resize(log2Up(NUM_PE))
    
      when(pipelined_accum_done(target_row)) {
      goto(NEXT)
    }
  
    }
    READ_REQUEST.whenIsActive {

      goto(READ_CAPTURE)
    }

    READ_CAPTURE.whenIsActive {
      // data has safely arrived at the output of the multiplexer tre
      resultReg := final_readback_bus
      
      goto(NEXT)
    }
/* 
    DRAIN_Y.whenIsActive{
        
        //   ppBuf.io.writeAddressY := writeAddress
        // ppBuf.io.writeDataY    := resultReg
        writeAddressY := decodedInst.arg2.asUInt.resize(writeAddressY.getWidth) //pp_address for y
        // to simplify design, we automatically only consider the last PE/column given the row in argument 1
        // and therefore ignore argument 2. similar to a pipelined systolic array.
        //(decodedInst.arg2.asUInt).asBits 
        tile.outputData.valid := True 
        resultReg := peSignals(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))).outputTile.asBits

        writeEnableY := True
        goto(FETCH)
    } */
   /*  FLUSH_Y.whenIsActive {
      goto(DONE)
    } */

    DONE.whenIsActive{
      //io.writeDone := True
      //tile.compEnd := True 

      pc.clear()      
      goto(IDLE)
      
    }
    /* ERROR.whenIsActive{
      //io.error := True
    } */
  }
  

  val isDraining = fsm.isActive(fsm.READ_REQUEST) || fsm.isActive(fsm.READ_CAPTURE)
  //tileTree.io.clear := isDraining
  
  val writeEnableY = Bool()
  writeEnableY := False

  ppBuf.io.writeEnableY1 := writeEnableY && !writeTarget
  ppBuf.io.writeEnableY2 := writeEnableY && writeTarget

  ppBuf.bufferY1.simPublic()
  ppBuf.bufferY2.simPublic()
  

  /* when(writeEnableY1 || writeEnableY2) {
      writeAddress := writeAddress + 1
  } */

 ppBuf.bufferY1.simPublic()

  //tile.loadStart := ap_start           
  
  //tile.computeDone := ap_done
  ap_done := fsm.isActive(fsm.DONE)  
  ap_idle := fsm.isActive(fsm.IDLE)  


 when(fsm.isActive(fsm.LOAD_INSTR)) {
    // Instructions are fetched using the X0 channel
    fetch_x0.io.fetchCmd.valid   := activeFetchCmdValid
    fetch_x0.io.fetchCmd.payload := activeFetchCmdPayload
    activeFetchCmdFire           := fetch_x0.io.fetchCmd.fire
    activeFetchRspValid          := fetch_x0.io.fetchRsp.valid
    activeFetchRspPayload        := fetch_x0.io.fetchRsp.payload
  } .elsewhen(use_x0) {
    fetch_x0.io.fetchCmd.valid   := activeFetchCmdValid
    fetch_x0.io.fetchCmd.payload := activeFetchCmdPayload
    activeFetchCmdFire           := fetch_x0.io.fetchCmd.fire
    activeFetchRspValid          := fetch_x0.io.fetchRsp.valid
    activeFetchRspPayload        := fetch_x0.io.fetchRsp.payload
  } .elsewhen(use_x1) {
    fetch_x1.io.fetchCmd.valid   := activeFetchCmdValid
    fetch_x1.io.fetchCmd.payload := activeFetchCmdPayload
    activeFetchCmdFire           := fetch_x1.io.fetchCmd.fire
    activeFetchRspValid          := fetch_x1.io.fetchRsp.valid
    activeFetchRspPayload        := fetch_x1.io.fetchRsp.payload
  } .elsewhen(use_w0) {
    fetch_w0.io.fetchCmd.valid   := activeFetchCmdValid
    fetch_w0.io.fetchCmd.payload := activeFetchCmdPayload
    activeFetchCmdFire           := fetch_w0.io.fetchCmd.fire
    activeFetchRspValid          := fetch_w0.io.fetchRsp.valid
    activeFetchRspPayload        := fetch_w0.io.fetchRsp.payload
  } .otherwise {
    fetch_w1.io.fetchCmd.valid   := activeFetchCmdValid
    fetch_w1.io.fetchCmd.payload := activeFetchCmdPayload
    activeFetchCmdFire           := fetch_w1.io.fetchCmd.fire
    activeFetchRspValid          := fetch_w1.io.fetchRsp.valid
    activeFetchRspPayload        := fetch_w1.io.fetchRsp.payload
  }
 //debug
/*   ppBuf.io.readAddress := Mux(
    fsm.isActive(fsm.WAIT_DISTRIBUTE), 
    U(0), // FORCE IT TO READ TILE 0
    decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth)
  ) */
  spinal.lib.bus.amba4.axilite.AxiLite4SpecRenamer(io.s_axi_control)
  spinal.lib.bus.amba4.axi.Axi4SpecRenamer(io.axi_x0)
  spinal.lib.bus.amba4.axi.Axi4SpecRenamer(io.axi_x1)
  spinal.lib.bus.amba4.axi.Axi4SpecRenamer(io.axi_w0)
  spinal.lib.bus.amba4.axi.Axi4SpecRenamer(io.axi_w1)
  spinal.lib.bus.amba4.axi.Axi4SpecRenamer(io.axi_y)
}

object TopLevelTestbench extends App {
  //generate config
  
  val venvPython = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/venv/bin/python"

  implicit val tconf: gemacc.src.sim.seq.SystemConfig = new SystemConfig {

  }
  SimConfig.withWave.compile(new TopLevel(tconf)).doSim { dut =>

    def writeAxiLite(addr: Long, data: Long): Unit = {
      val bus = dut.io.s_axi_control
      bus.aw.valid #= true
      bus.aw.payload.addr #= addr
      bus.w.valid #= true
      bus.w.payload.data #= data
      bus.w.payload.strb #= 0xF // 4 bytes valid
      bus.b.ready #= true

      var awDone = false
      var wDone = false
      var bDone = false

      while (!bDone) {
        if (bus.aw.valid.toBoolean && bus.aw.ready.toBoolean) awDone = true
        if (bus.w.valid.toBoolean && bus.w.ready.toBoolean) wDone = true
        if (bus.b.valid.toBoolean && bus.b.ready.toBoolean) bDone = true

        dut.clockDomain.waitSampling()

        if (awDone) bus.aw.valid #= false
        if (wDone) bus.w.valid #= false
        if (bDone) bus.b.ready #= false
      }
    }

    def readAxiLite(addr: Long): Long = {
      val bus = dut.io.s_axi_control
      bus.ar.valid #= true
      bus.ar.payload.addr #= addr
      bus.r.ready #= true

      var arDone = false
      var rDone = false
      var readData = 0L

      while (!rDone) {
        if (bus.ar.valid.toBoolean && bus.ar.ready.toBoolean) arDone = true
        if (bus.r.valid.toBoolean && bus.r.ready.toBoolean) {
          rDone = true
          readData = bus.r.payload.data.toLong
        }

        dut.clockDomain.waitSampling()

        if (arDone) bus.ar.valid #= false
        if (rDone) bus.r.ready #= false
      }
      readData
    }
    
    val num_tests = tconf.num_tests
    var success = 0

    val SIM_BASE_ADDR = 0x0000
    var CURRENT_ADDR = SIM_BASE_ADDR
    dut.clockDomain.forkStimulus(period = 5000) // 5000 ps, equivalent to 5ns or 200 mhz

    val config = AxiMemorySimConfig(maxOutstandingReads = 128)
    val hbmSimX0 = AxiMemorySim(dut.io.axi_x0, dut.clockDomain, config) // change to have around 288ns-300 ns clock cycle delay 
    val hbmSimX1 = AxiMemorySim(dut.io.axi_x1, dut.clockDomain, config)
    val hbmSimW0 = AxiMemorySim(dut.io.axi_w0, dut.clockDomain, config)
    val hbmSimW1 = AxiMemorySim(dut.io.axi_w1, dut.clockDomain, config)
    val hbmSimY = AxiMemorySim(dut.io.axi_y, dut.clockDomain, config)
    // use 5ns clock frequency for simulation
    hbmSimX0.start()
    hbmSimX1.start()
    hbmSimW0.start()
    hbmSimW1.start()
    hbmSimY.start()

    dut.io.s_axi_control.aw.valid #= false
    dut.io.s_axi_control.w.valid  #= false
    dut.io.s_axi_control.ar.valid #= false
    dut.io.s_axi_control.b.ready  #= false
    dut.io.s_axi_control.r.ready  #= false




    
    for(testIdx <- 0 until num_tests){
      
      //dut.tile.loadStart #= false
      //dut.tile.inputData.valid #= false
      //dut.tile.inputData.payload #= 0
      dut.clockDomain.waitSampling(5)

      val MATRIX_SIZE = tconf.N
      //val matrixX = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(5))
      //val matrixW = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(5))

      val matrixX = Array.ofDim[Byte](MATRIX_SIZE, MATRIX_SIZE)
      val matrixW = Array.ofDim[Byte](MATRIX_SIZE, MATRIX_SIZE)
      for(m <- 0 until MATRIX_SIZE; k <- 0 until MATRIX_SIZE) {
        if(m == k){
          matrixX(m)(k) = 1
        } else{
          matrixX(m)(k) = 0
        }
      }
      for(k <- 0 until MATRIX_SIZE; n <- 0 until MATRIX_SIZE) {
        
        matrixW(k)(n) = (n).toByte
      }

      //val matrixX = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(10).toByte)
      //val matrixW = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(10).toByte)



      val expectedMatrixY = Array.ofDim[Long](MATRIX_SIZE, MATRIX_SIZE)
      for(m <- 0 until MATRIX_SIZE; n <- 0 until MATRIX_SIZE; k <- 0 until MATRIX_SIZE) {
        expectedMatrixY(m)(n) += (matrixX(m)(k) * matrixW(k)(n))
      }

      def writeMatrixToFile(filename: String, matrix: Array[Array[Byte]]): Unit = { // human-readable format
        val writer = new PrintWriter(new File(filename))
        try {
          for (row <- matrix) {
            writer.println(row.mkString(" "))
          }
        } finally {
          writer.close() 
        }
      }
      val working_dir = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/simWorkspace"
      println(s"--- Test $testIdx: Saving Test Matrices to Disk ---")
      writeMatrixToFile(s"$working_dir/x_matrix_$testIdx.txt", matrixX)
      writeMatrixToFile(s"$working_dir/w_matrix_$testIdx.txt", matrixW)

      val x_file = "x_matrix.bin"
      val w_file = "w_matrix.bin"

      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(x_file)))) { out => // binary format for HBM
        val rows = matrixX.length
        val cols = if (rows > 0) matrixX(0).length else 0

        for (row <- matrixX) {
          for (value <- row) {
            out.writeByte(value) 
          }
        }
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $x_file")
      )
      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(w_file)))) { out => 
        val rows = matrixW.length
        val cols = if (rows > 0) matrixW(0).length else 0

        for (row <- matrixW) {
          for (value <- row) {
            out.writeByte(value) 
          }
        }
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $w_file")
      )
    
      hbmSimX0.memory.loadBinary(address = CURRENT_ADDR, file = x_file)
      hbmSimX1.memory.loadBinary(address = CURRENT_ADDR, file = x_file)

      val X_BASE_ADDR = CURRENT_ADDR
      CURRENT_ADDR += 4194304// all elements are 1 byte, we add  2^21 since the last 20 bits are always masked out
      val W_BASE_ADDR = CURRENT_ADDR
      hbmSimW0.memory.loadBinary(address = CURRENT_ADDR, file = w_file)
      hbmSimW1.memory.loadBinary(address = CURRENT_ADDR, file = w_file)

      CURRENT_ADDR += 4194304
      val Y_BASE_ADDR = CURRENT_ADDR
            // reserve bytes for Y matrix 
      CURRENT_ADDR += tconf.M * tconf.N * (tconf.YdataBits / 8)

      val INST_BASE_ADDR = CURRENT_ADDR

      //dut.io.hbmBaseAddressX #= X_BASE_ADDR
      //dut.io.hbmBaseAddressW #= W_BASE_ADDR
      //dut.io.hbmBaseAddressY #= Y_BASE_ADDR

      println("--- Configuring HBM Base Addresses via AXI-Lite ---")
      
      // write X Base Address (0x10 and 0x14)
      writeAxiLite(0x10, X_BASE_ADDR & 0xFFFFFFFFL)
      writeAxiLite(0x14, (X_BASE_ADDR & 0xFFFF00000000L) >> 32)

      // write W Base Address (0x18 and 0x1C)

     


      writeAxiLite(0x18, W_BASE_ADDR & 0xFFFFFFFFL)
      writeAxiLite(0x1C, (W_BASE_ADDR & 0xFFFF00000000L) >> 32)

      // write Y Base Address (0x20 and 0x24)
      writeAxiLite(0x20, Y_BASE_ADDR & 0xFFFFFFFFL)
      writeAxiLite(0x24, (Y_BASE_ADDR & 0xFFFF00000000L) >> 32)

  

      // generate instructions


      if(testIdx == 0){
          println("Compiling instructions..")

        try {
          val pythonOutput = Seq(venvPython, "/home/Chris/Documents/Bachelor Thesis/Custom_Code/hw/spinal/fpga_accelerator/gemacc/src/sim/seq/compiler.py", "0", X_BASE_ADDR.toString, W_BASE_ADDR.toString, Y_BASE_ADDR.toString).!!
          
          println("Compiler finished.")
          println(pythonOutput)
        } catch {
          case e: RuntimeException => 
            println(s"Error running script: ${e.getMessage}")
        }
        hbmSimX0.memory.loadBinary(address = CURRENT_ADDR, file = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/output.bin") // load instructions
        //dut.io.hbmInstrAddress #= CURRENT_ADDR
        println(s"CURRENT_ADDR BEFORE LOADING INSTRUCTION ADDRESS: $CURRENT_ADDR")
        val b = (INST_BASE_ADDR & 0xFFFF00000000L) >> 32
        val a = INST_BASE_ADDR & 0xFFFFFFFFL
        println(s"VALUES WRITTEN: $a $b")
        writeAxiLite(0x28, a)
        writeAxiLite(0x2C, b)
       
        val instr_file = new File("/home/Chris/Documents/Bachelor Thesis/Custom_Code/output.bin")
        val instr_payload_size = instr_file.length()
        CURRENT_ADDR = CURRENT_ADDR + instr_payload_size.toInt //(tconf.INST_COUNT * tconf.INST_WIDTH) / 8
      }
      
     
      val X_BASE_ADDR_STR = X_BASE_ADDR.toHexString
      val W_BASE_ADDR_STR = W_BASE_ADDR.toHexString
      val Y_BASE_ADDR_STR = Y_BASE_ADDR.toHexString
      val INST_BASE_ADDR_STR = INST_BASE_ADDR.toHexString
      println(s"X_BASE_ADDR $X_BASE_ADDR_STR W_BASE_ADDR $W_BASE_ADDR_STR Y_BASE_ADDR $Y_BASE_ADDR_STR")
     /*  println("===========X in hbm memory===============")
      for(i <- 0 until tconf.M){
        for(j <- 0 until tconf.K){
          val result = hbmSim.memory.read(X_BASE_ADDR + j + i*tconf.K)
          print(s" $result ")
        }
        println()
      }
      println("===========W in hbm memory===============")
      for(i <- 0 until tconf.K){
        for(j <- 0 until tconf.N){
          val result = hbmSim.memory.read(W_BASE_ADDR + j + i*tconf.N)
          print(s" $result ")
        }
        println()
      }
      println("===============================") */


      // reserve bytes for Y matrix 

      println("--- Signaling Start (ap_start) ---")
      writeAxiLite(0x00, 1) // Set ap_start = 1
      writeAxiLite(0x00, 0) // Clear ap_start back to 0 (pulse it!)
      //dut.tile.loadStart #= true
      dut.clockDomain.waitSampling()
      //dut.tile.loadStart #= false
      
      println("--- Waiting for Matrix Multiply to Finish ---")
     /*  dut.clockDomain.onSamplings {
  // Check if the PE is enabled
        if (dut.peArray(0)(0).io.enable.toBoolean) {
          
          // Drill all the way down to the specific row and column of the tile!
          // This reads the raw UInt, which safely supports .toBigInt or .toLong
          val x_in  = dut.peArray(0)(0).io.x_tile(0)(0).toBigInt
          val w_in  = dut.peArray(0)(0).io.w_tile(0)(0).toBigInt
          
          // Assuming outputTile/accumTile is also a 2D Vec
          val accum = dut.peArray(0)(0).io.outputTile(0)(0).toBigInt
          println(s"[Cycle ${simTime()}] PE(0,0) -> X: $x_in | W: $w_in | Accum: $accum")
        }
      } */
      var isRunning = false
      var isDone = false

      while (!isDone) {
        val status = readAxiLite(0x00)
        val ap_idle = (status & 0x4) != 0 // Bit 2 is ap_idle

        if (!isRunning && !ap_idle) {
          isRunning = true // The FSM has successfully left the IDLE state
          println("Hardware is now running...")
        } 
        else if (isRunning && ap_idle) {
          isDone = true // The FSM has returned to IDLE, meaning it finished!
          println("Computation complete!")
        } 
        else {
          dut.clockDomain.waitSampling(10) // Wait 50ns before checking again
        }
      }
  
    dut.clockDomain.waitSampling(50)
    hbmSimY.memory.saveBinary(
      address = Y_BASE_ADDR, 
      len = tconf.M * tconf.N, 
      file = "fpga_computed_Y.bin"
    )
    println("==============Expected Matrix=============")
    for(i <- 0 until tconf.M){
      for(j <- 0 until tconf.N){
        val result = expectedMatrixY(i)(j)
        print(s" $result ")
      }
      println()
    }
    println("==============Result=============")

    for(i <- 0 until tconf.M){
      for(j <- 0 until tconf.N){
        val y_bytes = tconf.YdataBits/8
        val rawResult = hbmSimY.memory.readBigInt(Y_BASE_ADDR + y_bytes*j + y_bytes*i*tconf.N, length = y_bytes)
        val result = rawResult.toInt
        assert(result == expectedMatrixY(i)(j))
        print(s" $result ")
      }
      println("")
    }
    val printIdx = testIdx + 1
    println(s"Test $printIdx/$num_tests passed.")

    }
    
    //println(s"Succeeded $success out of $num_tests tests.")
    println(s"FPGA Hardware Time: ${simTime() / 1000} ns")
  }

}

object GenerateTopLevel extends App {
  implicit val tconf = new SystemConfig {}

  val config = SpinalConfig(
    targetDirectory = "verilog", // <--- This points it to your empty folder!
    defaultConfigForClockDomains = ClockDomainConfig(resetActiveLevel = HIGH) // Match to your FPGA board's reset button
  )

  //config.generateVerilog(new TopLevel(tconf))
  
  config.generateSystemVerilog(new TopLevel(tconf))
}