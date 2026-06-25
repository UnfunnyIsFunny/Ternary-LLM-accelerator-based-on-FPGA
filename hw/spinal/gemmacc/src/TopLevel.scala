package gemmacc.src
import gemmacc.src.PingPongBuffer
import gemmacc.src.PE
import gemmacc.sim._
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.lib.bus.amba4.axi._
import spinal.lib.{master, slave}
import spinal.lib.bus.amba4.axilite.{AxiLite4, AxiLite4Config, AxiLite4SlaveFactory, AxiLite4SpecRenamer}
import gemmacc.coyote.{AXI4SR, ReqT, ack_t}
import gemmacc.{SystemConfig, OpCodes, Decode}

class TopLevel(conf: SystemConfig, opcodes: OpCodes) extends Component {
  def safeLog2Up(value: Int): Int = Math.max(1, log2Up(value))

  // CONFIG AND CONSTANTS

  val K_TILE     = conf.K_TILE
  val N_TILE     = conf.N_TILE
  val M_TILE     = conf.M_TILE
  val BUS_WIDTH  = conf.BUS_WIDTH
  val INST_WIDTH = conf.INST_WIDTH
  val NUM_PE     = conf.NUM_PE
  val INST_COUNT = conf.INST_COUNT

  val dataWidth           = conf.BUS_WIDTH         
  val INSTRUCTIONS_PER_FETCH = conf.BUS_WIDTH / conf.INST_WIDTH
  val NUM_VARS            = 16
  val TOTAL_INSTR_BEATS   = (conf.INST_COUNT * conf.INST_WIDTH + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH

  

  // --- NEW: Tiled Memory Architecture Constants ---
  val TILE_BYTES_X = (M_TILE * K_TILE * conf.XdataBits) / 8
  val TILE_BYTES_W = (K_TILE * N_TILE * conf.WdataBits) / 8
  val TILE_BYTES_Y = (M_TILE * N_TILE * conf.YdataBits) / 8

  // Calculate the exact number of 512-bit (64-byte) AXI beats required per tile
  val BEATS_X = Math.max(1, TILE_BYTES_X / (conf.BUS_WIDTH / 8))
  val BEATS_W = Math.max(1, TILE_BYTES_W / (conf.BUS_WIDTH / 8))
  val BEATS_Y = Math.max(1, TILE_BYTES_Y / (conf.BUS_WIDTH / 8))

  // IO Definition
  val io = new Bundle {
    val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
    val sq_rd = master Stream(ReqT())
    val sq_wr = master Stream(ReqT())
    val cq_rd = slave Stream(ack_t())
    val cq_wr = slave Stream(ack_t())
    val axis_card_recv = slave(AXI4SR())
    val axis_card_send = master(AXI4SR())
    //debug
/*     val fsm_stateReg        = out Bits()
    val ap_start            = out Bool()
    val ap_done             = out Bool()
    val ap_idle             = out Bool()
    val reg_M               = out UInt(64 bits)
    val reg_N               = out UInt(64 bits)
    val reg_K               = out UInt(64 bits)
    val hbmBaseAddressX_reg = out UInt(48 bits)
    val hbmBaseAddressW_reg = out UInt(48 bits)
    val hbmBaseAddressY_reg = out UInt(48 bits)
    val hbmInstrAddress     = out UInt(48 bits)
    val resultReg           = out Bits(conf.Y_TILE_SIZE bits) */
  }

  // AXI-Lite slave & ctrl registers
  
  val ctrl = new AxiLite4SlaveFactory(io.axi_ctrl, useWriteStrobes = true)
  
  val ap_start = ctrl.createReadAndWrite(Bool(), address = 0x00, bitOffset = 0) init(False)
  val ap_done  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 1)  init(False)
  val ap_idle  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 2)

  val reg_M = ctrl.createReadAndWrite(UInt(64 bits), address = 0x30, bitOffset = 0) init(0)
  val reg_N = ctrl.createReadAndWrite(UInt(64 bits), address = 0x38, bitOffset = 0) init(0)
  val reg_K = ctrl.createReadAndWrite(UInt(64 bits), address = 0x40, bitOffset = 0) init(0)

  val hbmBaseAddressX_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x10, bitOffset = 0) init(0)
  val hbmBaseAddressW_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x18, bitOffset = 0) init(0)
  val hbmBaseAddressY_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x20, bitOffset = 0) init(0)
  val hbmInstrAddress     = ctrl.createReadAndWrite(UInt(48 bits), address = 0x28, bitOffset = 0) init(0)
  
  val TOTAL_INSTR_COUNT = ctrl.createReadAndWrite(UInt(32 bits), address = 0x70, bitOffset = 0) init(0)
  val CURRENT_INSTR_BEATS = (TOTAL_INSTR_COUNT * conf.INST_WIDTH + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH // how many beats it takes for the current instruction payload

  // Local buffers 
  val ppBuf   = new PingPongBuffer(conf)
  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = conf.INST_COUNT)
  val varBank = Vec(Reg(UInt(32 bits)) init(0), NUM_VARS)

  // Global counters
  val pc              = Counter(conf.INST_COUNT) 
  val cnt_instr_beats = Counter(TOTAL_INSTR_BEATS + 1)
  val writeIdx        = Counter(INSTRUCTIONS_PER_FETCH)
  
  val cnt_load_beats  = Counter(Math.max(BEATS_X, BEATS_W) + 1)
  val cnt_store_beats = Counter(BEATS_Y + 1)

  val instrCmdSent           = Reg(Bool()) init(False)
  val aw_fired               = RegInit(False)
  val w_fired                = RegInit(False)
  val cq_fired               = RegInit(False)
  val active_read_base_addr  = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val active_write_base_addr = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val pe_send_mode           = Reg(UInt(2 bits)) init(conf.PE_SINGLE)
  
  val loadReg = Reg(Bits(Math.max(TILE_BYTES_X, TILE_BYTES_W) * 8 bits))

  // Instruction Fetch & Decode Pipeline
  val axiReadData           = Reg(Bits(conf.BUS_WIDTH bits)) 
  val rawUnpackedValuesInst = axiReadData.as(Vec(Bits(conf.INST_WIDTH bits), INSTRUCTIONS_PER_FETCH))

  val instWriteEnable = Bool()
  val instWriteData   = Bits(INST_WIDTH bits)
  val instWriteAddr   = Reg(UInt(32 bits)) init(0)
  
  instWriteEnable := False
  instWriteData   := EndiannessSwap(rawUnpackedValuesInst(writeIdx.value))
  instBuf.write(address = instWriteAddr.resize(safeLog2Up(conf.INST_COUNT) bits), data = instWriteData, enable = instWriteEnable)

  val rawInst     = instBuf.readSync(pc)
  val currInst    = RegNext(rawInst)
  val decodedInst = Decode(currInst)(conf)  

  val matrixType = decodedInst.arg5 
  val isX        = matrixType === conf.X
  val target_row = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))
  val target_col = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))
  val row_index  = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))
  val col_index  = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))

  // Dataflow and tiling
  val readTarget    = Bool()
  val writeTarget   = Bool()
  val resultReg     = Reg(Bits(conf.Y_TILE_SIZE bits))
  val writeAddress  = UInt(log2Up(conf.NUM_TILES) bits) 
  val writeAddressY = UInt(log2Up(conf.NUM_TILES_Y) bits)
  val writeEnableY  = Bool()

  writeAddressY := 0
  writeEnableY  := False
  writeAddress  := decodedInst.arg2.asUInt.resize(writeAddress.getWidth)
  readTarget    := ppBuf.io.readTarget
  writeTarget   := ppBuf.io.writeTarget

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

  val x_flat = x_word.subdivideIn(8 bits).map(_.asUInt)
  val w_flat = w_word.subdivideIn(8 bits).map(_.asUInt)

  val x_tile = Vec(for(m <- 0 until M_TILE) yield { Vec(for(k <- 0 until K_TILE) yield x_flat(m * K_TILE + k)) })
  val w_tile = Vec(for(k <- 0 until K_TILE) yield { Vec(for(n <- 0 until N_TILE) yield w_flat(k * N_TILE + n)) })
  val w_tile_tree = Vec(for(row <- 0 until NUM_PE) yield RegNext(w_tile))

  // PE Grid Instantiation & Wiring
  val peArray              = Array.ofDim[PE](NUM_PE, NUM_PE)  
  val startAccumulate      = Vec(Bool(), NUM_PE)  
  val stream_X_column      = Vec(Bool(), NUM_PE)  
  val streamW_cmds         = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val clear_cmds           = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val enable_cmds          = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_computeDone    = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_accumulateDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_outputs        = Vec(Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE), NUM_PE)

  val all_array_computeDone = array_computeDone.asBits.andR

  stream_X_column.foreach(_ := False)
  streamW_cmds.foreach(_.foreach(_ := False))
  clear_cmds.foreach(_.foreach(_ := False))
  enable_cmds.foreach(_.foreach(_ := False))

  for (i <- 0 until NUM_PE){
    peArray(i) = new Array[PE](NUM_PE)
    startAccumulate(i) := False
    for (j <- 0 until NUM_PE){
      val PE_j = new PE(isAccumulator = true, inputWidthX = conf.XdataBits, inputWidthW = conf.WdataBits, accumWidth = conf.YdataBits, conf = conf)
      
      PE_j.io.enable  := enable_cmds(i)(j)
      PE_j.io.streamW := RegNext(streamW_cmds(i)(j), init = False)
      PE_j.io.clear   := clear_cmds(i)(j) || ap_start
      PE_j.io.w_tile  := w_tile_tree(i)
      
      array_computeDone(i)(j)    := PE_j.io.computeDone
      array_accumulateDone(i)(j) := PE_j.io.accumulateDone
    
      if(i == 0){
        PE_j.io.x_tile  := x_tile
        PE_j.io.streamX := stream_X_column(j)
      } else {
        PE_j.io.x_tile  := peArray(i-1)(j).io.x_out
        PE_j.io.streamX := peArray(i-1)(j).io.streamX_out
      }

      if(j == 0){
        PE_j.io.accumTile.clearAll()
        PE_j.io.accumulate := startAccumulate(i)
      } else {
        PE_j.io.accumTile  := peArray(i)(j-1).io.outputTile
        PE_j.io.accumulate := peArray(i)(j-1).io.accumulateDone
      }
      peArray(i)(j) = PE_j
    }
  }

  // Aggregate PE Array Outputs & Setup Readback
  for (row <- 0 until NUM_PE) {
    for (col <- 0 until NUM_PE) {
      array_outputs(row)(col) := peArray(row)(col).io.outputTile.asBits
    }
  }

  val pipelined_accum_done = Vec(
    for (row <- 0 until NUM_PE) yield { RegNext(array_accumulateDone(row)(NUM_PE - 1), init = False) }
  )
  val all_pipelined_accum_done = pipelined_accum_done.asBits.andR 

  val selected_col_per_row = Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE)
  for (row <- 0 until NUM_PE) {
    selected_col_per_row(row) := array_outputs(row)(col_index)
  }
  
  val row_mux_regs       = RegNext(selected_col_per_row)
  val row_index_reg      = RegNext(row_index)
  val final_readback_bus = row_mux_regs(row_index_reg)

  // PP Buffer wiring
  ppBuf.io.readDone      := False
  ppBuf.io.start         := ap_start 
  ppBuf.io.writeAddress  := decodedInst.arg2.asUInt.resize(ppBuf.io.writeAddress.getWidth)
  //ppBuf.io.dataType      := decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth)
  ppBuf.io.writeAddressY := writeAddressY
  ppBuf.io.writeDataY    := resultReg
  ppBuf.io.dataIn.valid  := False
  
  // Maps the flat tile register directly to the PP Buffer
  ppBuf.io.dataIn.payload:= loadReg.resized
  
  //ppBuf.io.readAddress   := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth) 
  ppBuf.io.readAddressY  := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth)
  ppBuf.io.writeEnableY1 := writeEnableY && !writeTarget
  ppBuf.io.writeEnableY2 := writeEnableY && writeTarget

  val dist_base_X = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init(0)
  val dist_base_W = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init(0)
  val start_dist_fsm = RegInit(False)
  val dist_fsm_busy  = RegInit(False)
  
  val dist_force_read_addr = UInt(log2Up(conf.NUM_TILES) bits)
  val dist_force_data_type = UInt(2 bits)
  dist_force_read_addr := 0
  dist_force_data_type := 0
  start_dist_fsm := False 

  // non blocking seperate FSM for syncing and distributing to pcs. this allows us to load in parallel to sync/distr as well as computation
  val distFsm = new StateMachine {
    val IDLE = new State with EntryPoint
    val DIST_X_ADDR, DIST_X_SEND, DIST_W_ADDR, DIST_W_SEND, SYNC = new State

    val col_cnt  = Counter(NUM_PE)
    val row_cnt  = Counter(NUM_PE)
    val sync_cnt = Counter(NUM_PE)

    IDLE.whenIsActive {
      dist_fsm_busy := False
      when(start_dist_fsm) {
        dist_fsm_busy := True
        col_cnt.clear()
        row_cnt.clear()
        goto(DIST_X_ADDR)
      }
    }

    // Cycle 1 sets read address
    DIST_X_ADDR.whenIsActive {
      dist_fsm_busy := True
      dist_force_read_addr := (dist_base_X + col_cnt.value).resized
      dist_force_data_type := conf.X
      goto(DIST_X_SEND)
    }

    //  Cycle 2 asserts Stream flag to capture data
    DIST_X_SEND.whenIsActive {
      dist_fsm_busy := True
      dist_force_read_addr := (dist_base_X + col_cnt.value).resized
      dist_force_data_type := conf.X
      
      stream_X_column(col_cnt.value) := True
      
      col_cnt.increment()
      when(col_cnt.willOverflowIfInc) {
        col_cnt.clear()
        goto(DIST_W_ADDR)
      } otherwise {
        goto(DIST_X_ADDR)
      }
    }

    DIST_W_ADDR.whenIsActive {
      dist_fsm_busy := True
      dist_force_read_addr := (dist_base_W + (row_cnt.value * U(NUM_PE)) + col_cnt.value).resized
      dist_force_data_type := conf.W
      goto(DIST_W_SEND)
    }

    DIST_W_SEND.whenIsActive {
      dist_fsm_busy := True
      dist_force_read_addr := (dist_base_W + (row_cnt.value * U(NUM_PE)) + col_cnt.value).resized
      dist_force_data_type := conf.W
      
      streamW_cmds(row_cnt.value)(col_cnt.value) := True
      
      col_cnt.increment()
      when(col_cnt.willOverflowIfInc) {
        row_cnt.increment()
        when(row_cnt.willOverflowIfInc) {
          row_cnt.clear()
          sync_cnt.clear()
          ppBuf.io.readDone := True 
          goto(SYNC)
        } otherwise {
          goto(DIST_W_ADDR)
        }
      } otherwise {
        goto(DIST_W_ADDR)
      }
    }

    // Sequentially enable rows to trigger computation, like in python mapping function
    SYNC.whenIsActive {
      dist_fsm_busy := True
      for(col <- 0 until NUM_PE) {
        enable_cmds(sync_cnt.value)(col) := True
      }
      sync_cnt.increment()
      when(sync_cnt.willOverflowIfInc) {
        //ppBuf.io.readDone := True // Flip the ping-pong buffer target once per loop
        goto(IDLE)
      }
    }
  }

  
  // MUX Read ports between Main FSM and the Distribute FSM
  ppBuf.io.readAddress   := Mux(dist_fsm_busy, dist_force_read_addr, decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth))
  ppBuf.io.dataType      := Mux(dist_fsm_busy, dist_force_data_type, decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth))


  case class AxiPayload() extends Bundle {
    val tdata = Bits(conf.BUS_WIDTH bits)
    val tkeep = Bits(64 bits)
    val tid   = UInt(6 bits)
    val tlast = Bool()
  }

  val axiPayloadStream = Stream(AxiPayload())
  // Timing fixes, this should only be applied to larger PE designs to reduce timing violations
  val pipelinedStream = axiPayloadStream.halfPipe()
  //val pipelinedStream  = axiPayloadStream.m2sPipe()

  // 3. Permanently connect the pipeline output to the physical IO
  io.axis_card_send.tvalid := pipelinedStream.valid
  io.axis_card_send.tdata  := pipelinedStream.payload.tdata
  io.axis_card_send.tkeep  := pipelinedStream.payload.tkeep
  io.axis_card_send.tid    := pipelinedStream.payload.tid
  io.axis_card_send.tlast  := pipelinedStream.payload.tlast
  
  pipelinedStream.ready    := io.axis_card_send.tready
  // Top FSM definition
  val fsm = new StateMachine {
    setEncoding(binarySequential)
    val IDLE   = new State with EntryPoint
    val LOAD_INSTR, WAIT_READ_INSTR, WRITE_INSTR, LOAD, CLEAR, STORE, FETCH, WAIT_FETCH, DECODE, EXEC_ASSIGN, EXEC_ADD, EXEC_LOOP,
        EXEC_COPY, DISTRIBUTE, WAIT_DISTRIBUTE, SYNC_PE, SYNC_PE_ROW, WAIT_PE,WAIT_PE_ALL, START_ACCUM, WAIT_ACCUM, READ_REQUEST, READ_CAPTURE, NEXT, DONE, DISTRIBUTE_ALL_SYNC, DISTRIBUTE_ALL, WAIT_ACCUM_ALL= new State
   
    // AXI Bus Default Assignments
    io.sq_rd.valid            := False
    io.sq_rd.payload.clearAll()
    io.sq_wr.valid            := False
    io.sq_wr.payload.clearAll()
    
    // REMOVE io.axis_card_send defaults!
    // REPLACE WITH:
    axiPayloadStream.valid    := False
    axiPayloadStream.payload.tdata := 0
    axiPayloadStream.payload.tkeep := 0
    axiPayloadStream.payload.tid   := 0
    axiPayloadStream.payload.tlast := False

    io.axis_card_recv.tready  := False
    io.cq_rd.ready            := True
    io.cq_wr.ready            := True
    //val delayTimer = Counter(16) // for wait_accum
    IDLE.whenIsActive {
        when(ap_start){ goto(LOAD_INSTR) }
    }
    
    LOAD_INSTR.onEntry { instrCmdSent := False }
    LOAD_INSTR.whenIsActive {
      when(cnt_instr_beats.value < CURRENT_INSTR_BEATS) {
        
        val instrAddr = hbmInstrAddress + (cnt_instr_beats.value * (conf.BUS_WIDTH / 8))
        io.sq_rd.valid         := !instrCmdSent
        io.sq_rd.last          := True
        io.sq_rd.payload.vaddr := instrAddr
        io.sq_rd.payload.len   := conf.BUS_WIDTH / 8 
        io.sq_rd.payload.pid   := 0
        
        when(io.sq_rd.fire) { instrCmdSent := True }
        io.axis_card_recv.tready := True
        
        when(io.axis_card_recv.tvalid) {
          axiReadData := io.axis_card_recv.tdata(conf.BUS_WIDTH - 1 downto 0)
          writeIdx.clear() 
          goto(WAIT_READ_INSTR)
        }
      } otherwise { goto(FETCH) }
    }
    
    WAIT_READ_INSTR.whenIsActive{ goto(WRITE_INSTR) }
    
    WRITE_INSTR.whenIsActive {
      when(instWriteAddr < conf.INST_COUNT){
        instWriteEnable := True
        instWriteAddr   := instWriteAddr + 1
      }
      when(writeIdx.willOverflowIfInc) {
        cnt_instr_beats.increment()
        goto(LOAD_INSTR)
      }
      writeIdx.increment()
    }

    FETCH.whenIsActive{ goto(WAIT_FETCH) }
    WAIT_FETCH.whenIsActive{ goto(DECODE) } 
    
    DECODE.whenIsActive{
      val row_val = varBank(decodedInst.arg3.asUInt.resize(log2Up(NUM_VARS)))
      val col_val = varBank(decodedInst.arg4.asUInt.resize(log2Up(NUM_VARS)))

      // Calculate Tiles Per Row by dividing full matrix dimension by tile size
      val tiles_per_row_X = (reg_K >> log2Up(K_TILE)).resize(32)
      val tiles_per_row_W = (reg_N >> log2Up(N_TILE)).resize(32)
      val tiles_per_row_Y = (reg_N >> log2Up(N_TILE)).resize(32)

      // Calculate Global Tile Index based on 2D position in the grid
      val tile_idx_X = (row_val * tiles_per_row_X) + col_val
      val tile_idx_W = (row_val * tiles_per_row_W) + col_val
      val tile_idx_Y = (row_val * tiles_per_row_Y) + col_val

      // Absolute byte address is simply Base + Tile_Index * Tile_Size
      active_read_base_addr := Mux(isX, 
        hbmBaseAddressX_reg + (tile_idx_X * U(TILE_BYTES_X)).resize(48), 
        hbmBaseAddressW_reg + (tile_idx_W * U(TILE_BYTES_W)).resize(48)
      )

      active_write_base_addr := hbmBaseAddressY_reg + (tile_idx_Y * U(TILE_BYTES_Y)).resize(48)
      
      switch(decodedInst.opcode) {
        is(0)                   { goto(NEXT) }
        is(opcodes.ASSIGN)         { goto(EXEC_ASSIGN) }
        is(opcodes.ADD)            { goto(EXEC_ADD) }
        is(opcodes.LOOP)           { goto(EXEC_LOOP) }
        is(opcodes.LOAD_PP)        { goto(LOAD) }
        is(opcodes.STORE_PP)       { goto(STORE) }
        is(opcodes.SEND_TO_PE)     { pe_send_mode := conf.PE_SINGLE; goto(DISTRIBUTE) }
        is(opcodes.SEND_TO_PE_COL) { pe_send_mode := conf.PE_COL; goto(DISTRIBUTE) }
        is(opcodes.SEND_TO_PE_ROW) { pe_send_mode := conf.PE_ROW; goto(DISTRIBUTE) }
        is(opcodes.GET_FROM_PE)    { goto(READ_REQUEST) }
        is(opcodes.SYNC_PE)        { goto(SYNC_PE) }
        is(opcodes.SYNC_PE_ROW)    { goto(SYNC_PE_ROW) }
        is(opcodes.WAIT_FINISHED)  { goto(WAIT_PE) }
        is(opcodes.WAIT_FINISHED_ALL) {goto(WAIT_PE_ALL)}
        is(opcodes.SEND_TO_ACC)    { goto(START_ACCUM) }
        is(opcodes.WAIT_ACC)       { goto(WAIT_ACCUM) }
        is(opcodes.WAIT_ACC_ALL)   { goto(WAIT_ACCUM_ALL)}
        is(opcodes.CLEAR_PE)       { goto(CLEAR) }   
        is(opcodes.END)            { goto(DONE) }
        is(opcodes.COPY)           { goto(EXEC_COPY) }
        is(opcodes.DISTRIBUTE_AND_SYNC_ALL) { // Trigger PE controller FSM
          dist_base_X := decodedInst.arg1.asUInt.resized
          dist_base_W := decodedInst.arg2.asUInt.resized
          start_dist_fsm := True
          goto(NEXT)
        }
        is(opcodes.SEND_TO_ACC_ALL) { // Start accumulation for all PEs
          startAccumulate.foreach(_ := True)
          goto(NEXT)
        }

      }
    }
  
    EXEC_ASSIGN.whenIsActive {
        varBank(decodedInst.arg1.asUInt.resize(log2Up(NUM_VARS))) := decodedInst.arg2.asUInt.resize(32)
        goto(NEXT)
    }

    EXEC_ADD.whenIsActive {
        val idx = decodedInst.arg1.asUInt.resize(log2Up(NUM_VARS))
        varBank(idx) := varBank(idx) + decodedInst.arg2.asUInt.resize(32)
        goto(NEXT)
    }
    
    EXEC_COPY.whenIsActive{
      varBank(decodedInst.arg1.asUInt.resize(log2Up(NUM_VARS))) := varBank(decodedInst.arg2.asUInt.resize(log2Up(NUM_VARS)))
      goto(NEXT)
    }

    EXEC_LOOP.whenIsActive {
        val counter_idx = decodedInst.arg2.asUInt.resize(log2Up(NUM_VARS))
        val counter_val = varBank(counter_idx)
        
        when(counter_val > 1) {
            varBank(counter_idx) := counter_val - 1
            pc.value := decodedInst.arg1.asUInt.resize(pc.getWidth)
            goto(FETCH)
        } otherwise { goto(NEXT) }
    }

    NEXT.whenIsActive {
      when(pc.value =/= conf.INST_COUNT - 1) { pc.increment(); goto(FETCH) } 
      .otherwise { goto(DONE) }
    }
    
    CLEAR.whenIsActive { clear_cmds.foreach(_.foreach(_ := True)); goto(NEXT) }
    
    // -------------------------------------------------------------
    // BLOCK-LINEAR LOAD: Fetch entire contiguous tile in 1 request!
    // -------------------------------------------------------------
    LOAD.onEntry {
      aw_fired := False
      cnt_load_beats.clear()
    }

    LOAD.whenIsActive {      
      val fetchBytes = Mux(isX, U(TILE_BYTES_X, 32 bits), U(TILE_BYTES_W, 32 bits))
      val fetchBeats = Mux(isX, U(BEATS_X, 32 bits), U(BEATS_W, 32 bits))

      io.sq_rd.valid         := !aw_fired
      io.sq_rd.last          := True
      io.sq_rd.payload.vaddr := active_read_base_addr
      io.sq_rd.payload.len   := fetchBytes.resized
      io.sq_rd.payload.pid   := 0

      when(io.sq_rd.fire) { aw_fired := True }

      io.axis_card_recv.tready := True 
      ppBuf.io.dataIn.valid    := False

      when(io.axis_card_recv.tvalid && io.axis_card_recv.tready) {
        // Divide loadReg into 512-bit chunks and fill beat-by-beat
        val loadChunks = loadReg.subdivideIn(conf.BUS_WIDTH bits)
        val safe_idx = Mux(cnt_load_beats.value >= fetchBeats, U(0), cnt_load_beats.value).resized
        loadChunks(safe_idx) := io.axis_card_recv.tdata
        cnt_load_beats.increment()
      }
      
      when(cnt_load_beats.value === fetchBeats) {
        io.axis_card_recv.tready := False
        ppBuf.io.dataIn.valid := True 
        when(ppBuf.io.dataIn.ready) { 
          goto(NEXT)
        }
      }
    }  


    STORE.onEntry {
      aw_fired := False
      w_fired  := False
      cq_fired := False
      cnt_store_beats.clear()
    }
   
    STORE.whenIsActive {
      io.sq_wr.valid         := !aw_fired
      io.sq_wr.last          := True
      io.sq_wr.payload.vaddr := active_write_base_addr
      io.sq_wr.payload.len   := U(TILE_BYTES_Y, 32 bits).resized
      io.sq_wr.payload.pid   := 0
      
      when(io.sq_wr.fire) { aw_fired := True }
      when(io.cq_wr.valid) { cq_fired := True }

      val totalBeats = U(BEATS_Y, 32 bits)
      val isLastBeat = (cnt_store_beats.value === (totalBeats - 1))

      val storeChunks = resultReg.subdivideIn(conf.BUS_WIDTH bits)
      val safe_idx = Mux(w_fired, U(0), cnt_store_beats.value).resized
      
      // Drive the INPUT of the pipeline
      axiPayloadStream.valid         := aw_fired && !w_fired
      axiPayloadStream.payload.tdata := storeChunks(safe_idx)
      axiPayloadStream.payload.tkeep.setAll()
      axiPayloadStream.payload.tid   := 0
      axiPayloadStream.payload.tlast := isLastBeat

      // Advance FSM based on the input stream's ready signal
      when(axiPayloadStream.ready && axiPayloadStream.valid) {
        cnt_store_beats.increment()
        when(isLastBeat) {
          w_fired := True
        }
      }

      // Wait for the memory controller to acknowledge the physical write
      when(w_fired && cq_fired) { 
         goto(NEXT) 
      }
    }

    DISTRIBUTE_ALL.whenIsActive { //optimized instruction, just syncs all PE in 1-2 cycles instead of requiring a separate sync instruction for all PEs
      stream_X_column.foreach(_ := True)
      streamW_cmds.foreach(_.foreach(_ := True))
      ppBuf.io.readDone := True // Safely toggle the Ping-Pong buffer exactly ONCE
      goto(DISTRIBUTE_ALL_SYNC)
    }

    DISTRIBUTE_ALL_SYNC.whenIsActive {
      enable_cmds.foreach(_.foreach(_ := True))
      goto(NEXT)
    }

    DISTRIBUTE.whenIsActive { goto(WAIT_DISTRIBUTE) }
    WAIT_DISTRIBUTE.whenIsActive {
      when(decodedInst.arg5.asUInt === conf.X){
        switch(pe_send_mode){
          is(conf.PE_SINGLE) { /* ... */ }
          is(conf.PE_COL)    { stream_X_column(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True }
          is(conf.PE_ROW)    { /* ... */ }
        }
      }
      .elsewhen(decodedInst.arg5.asUInt === conf.W){
        switch(pe_send_mode){
          is(conf.PE_SINGLE) { streamW_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True }
          is(conf.PE_COL)    { /* ... */ }
          is(conf.PE_ROW)    { /* ... */ }
        }
      }
      ppBuf.io.readDone := True
      goto(NEXT)
    }

    SYNC_PE.whenIsActive{ enable_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True; goto(NEXT) }
    SYNC_PE_ROW.whenIsActive{ for(col <- 0 until NUM_PE){ enable_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(col) := True }; goto(NEXT) }
   /*  WAIT_PE.onEntry {
      delayTimer.clear()
    }
    
    WAIT_ACCUM_ALL.onEntry {
      delayTimer.clear()
    }
    WAIT_PE.onEntry {
      delayTimer.clear()
    }
    
    WAIT_PE_ALL.onEntry {
      delayTimer.clear()
    }

    WAIT_ACCUM_ALL.onEntry {
      delayTimer.clear()
    } */

    WAIT_PE.whenIsActive {
      //when(dist_fsm_busy) {
      //  delayTimer.clear() // CRITICAL: Keep timer reset until distFsm is done!
      //} elsewhen(delayTimer.value < 10) {
      //  delayTimer.increment() // Wait for PE flags to physically drop
      when (array_computeDone(target_row)(target_col)) { 
        goto(NEXT) 
      } 
    }

    WAIT_PE_ALL.whenIsActive {
      //when(dist_fsm_busy) {
      //  delayTimer.clear() // CRITICAL: Keep timer reset until distFsm is done!
      //} elsewhen(delayTimer.value < 10) {
      //  delayTimer.increment() // Wait for PE flags to physically drop
      when (all_array_computeDone) { 
        goto(NEXT) 
      } 
    }

    WAIT_ACCUM_ALL.whenIsActive { 
      //when(delayTimer.value < 10) {
      //  delayTimer.increment() // Wait for accumulator flush flags to drop
      when (all_pipelined_accum_done) { 
        goto(NEXT) 
      } 
    }


    START_ACCUM.whenIsActive{ startAccumulate(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))) := True; goto(NEXT) }
    WAIT_ACCUM.whenIsActive{ val target_row = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)); when(pipelined_accum_done(target_row)) { goto(NEXT) } }
    //WAIT_ACCUM_ALL.whenIsActive{when(all_pipelined_accum_done) { goto(NEXT) } }

    READ_REQUEST.whenIsActive { goto(READ_CAPTURE) }
    READ_CAPTURE.whenIsActive { resultReg := final_readback_bus; goto(NEXT) }
    
    DONE.whenIsActive{ 
      pc.clear()
      cnt_instr_beats.clear()
      writeIdx.clear()
      instWriteAddr := 0 
      goto(IDLE) 
    }
  }

  ap_done := fsm.isActive(fsm.DONE)  
  ap_idle := fsm.isActive(fsm.IDLE) 

  // Debug & ILA Signals
 
  val debug_pc          = ctrl.createReadOnly(UInt(32 bits), address = 0x48)
  val debug_instr_beats = ctrl.createReadOnly(UInt(32 bits), address = 0x50)
  val debug_load_cmds   = ctrl.createReadOnly(UInt(32 bits), address = 0x58)
  val debug_load_rsps   = ctrl.createReadOnly(UInt(32 bits), address = 0x60)
  val debug_fsm_state   = ctrl.createReadOnly(UInt(32 bits), address = 0x68)


  debug_pc          := pc.value.resized
  debug_instr_beats := cnt_instr_beats.value.resized
  debug_load_cmds   := cnt_load_beats.value.resized  // Re-mapped to observe beat counter
  debug_load_rsps   := cnt_store_beats.value.resized // Re-mapped to observe beat counter
  debug_fsm_state   := 0 // Default fallback */
  
  // ILA DEBUG SIGNALS
/*   io.ap_start := ap_start
  io.ap_done := ap_done
  io.ap_idle := ap_idle
  fsm.postBuild{ io.fsm_stateReg := fsm.stateReg.asBits }
  io.resultReg := resultReg
  io.reg_M               := reg_M
  io.reg_N               := reg_N
  io.reg_K               := reg_K
  io.hbmBaseAddressX_reg := hbmBaseAddressX_reg
  io.hbmBaseAddressW_reg := hbmBaseAddressW_reg
  io.hbmBaseAddressY_reg := hbmBaseAddressY_reg
  io.hbmInstrAddress     := hbmInstrAddress
 */
  // SOFTWARE DEBUG
   when(fsm.isActive(fsm.IDLE)){                  debug_fsm_state := 1
  } elsewhen(fsm.isActive(fsm.LOAD_INSTR)){      debug_fsm_state := 2
  } elsewhen(fsm.isActive(fsm.WAIT_READ_INSTR)){ debug_fsm_state := 3
  } elsewhen(fsm.isActive(fsm.WRITE_INSTR)){     debug_fsm_state := 3
  } elsewhen(fsm.isActive(fsm.LOAD)){            debug_fsm_state := 4
  } elsewhen(fsm.isActive(fsm.CLEAR)){           debug_fsm_state := 5
  } elsewhen(fsm.isActive(fsm.STORE)){           debug_fsm_state := 6
  } elsewhen(fsm.isActive(fsm.FETCH)){           debug_fsm_state := 7
  } elsewhen(fsm.isActive(fsm.WAIT_FETCH)){      debug_fsm_state := 8
  } elsewhen(fsm.isActive(fsm.DECODE)){          debug_fsm_state := 9
  } elsewhen(fsm.isActive(fsm.DISTRIBUTE)){      debug_fsm_state := 10
  } elsewhen(fsm.isActive(fsm.WAIT_DISTRIBUTE)){ debug_fsm_state := 11
  } elsewhen(fsm.isActive(fsm.SYNC_PE)){         debug_fsm_state := 12
  } elsewhen(fsm.isActive(fsm.SYNC_PE_ROW)){     debug_fsm_state := 13
  } elsewhen(fsm.isActive(fsm.WAIT_PE)){         debug_fsm_state := 14
  } elsewhen(fsm.isActive(fsm.START_ACCUM)){     debug_fsm_state := 15
  } elsewhen(fsm.isActive(fsm.WAIT_ACCUM)){      debug_fsm_state := 16
  } elsewhen(fsm.isActive(fsm.READ_REQUEST)){    debug_fsm_state := 17
  } elsewhen(fsm.isActive(fsm.READ_CAPTURE)){    debug_fsm_state := 18
  } elsewhen(fsm.isActive(fsm.NEXT)){            debug_fsm_state := 19
  } elsewhen(fsm.isActive(fsm.DONE)){            debug_fsm_state := 20
  } elsewhen(fsm.isActive(fsm.EXEC_ASSIGN)){     debug_fsm_state := 21
  } elsewhen(fsm.isActive(fsm.EXEC_ADD)){        debug_fsm_state := 22
  } elsewhen(fsm.isActive(fsm.EXEC_LOOP)){       debug_fsm_state := 23
  } 
}