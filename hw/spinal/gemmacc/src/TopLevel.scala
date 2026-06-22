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

class TopLevel(conf: SystemConfig) extends Component {
  def safeLog2Up(value: Int): Int = Math.max(1, log2Up(value))


  // CONFIG AND CONSTANTS

  val K_TILE     = conf.K_TILE
  val N_TILE     = conf.N_TILE
  val M_TILE     = conf.M_TILE
  val BUS_WIDTH  = conf.BUS_WIDTH
  val INST_WIDTH = conf.INST_WIDTH
  val NUM_PE     = conf.NUM_PE
  val INST_COUNT = conf.INST_COUNT

  val dataWidth          = conf.streamWidth         
  val bytesPerBeat       = dataWidth / 8  
  val BYTES_PER_Y_ELEMENT = conf.YdataBits / 8
  
  val INSTRUCTIONS_PER_FETCH = conf.BUS_WIDTH / conf.INST_WIDTH
  val BEATS_PER_TILE_ROW     = (conf.N_TILE * conf.YdataBits + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH
  val NUM_VARS               = 16
  val ROW_BITS               = conf.K_TILE * conf.XdataBits
  val TOTAL_INSTR_BEATS      = (conf.INST_COUNT * conf.INST_WIDTH + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH 

  
  // IO Definition
  
  val io = new Bundle {
    val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
    // queue
    val sq_rd = master Stream(ReqT())
    val sq_wr = master Stream(ReqT())
    val cq_rd = slave Stream(ack_t())
    val cq_wr = slave Stream(ack_t())
    // 1 axi channel
    val axis_card_recv = slave(AXI4SR())
    val axis_card_send = master(AXI4SR())
    // DEBUG SIGNALS
    val fsm_stateReg        = out Bits()
    val ap_start            = out Bool()
    val reg_M               = out UInt(64 bits)
    val reg_N               = out UInt(64 bits)
    val reg_K               = out UInt(64 bits)
    val hbmBaseAddressX_reg = out UInt(48 bits)
    val hbmBaseAddressW_reg = out UInt(48 bits)
    val hbmBaseAddressY_reg = out UInt(48 bits)
    val hbmInstrAddress     = out UInt(48 bits)
  }


  // AXI-Lite slave & ctrl registers

  val ctrl = new AxiLite4SlaveFactory(io.axi_ctrl, useWriteStrobes = true)
  
  val ap_start = ctrl.createReadAndWrite(Bool(), address = 0x00, bitOffset = 0)
  val ap_done  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 1)
  val ap_idle  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 2)

  val reg_M = ctrl.createReadAndWrite(UInt(64 bits), address = 0x30, bitOffset = 0)
  val reg_N = ctrl.createReadAndWrite(UInt(64 bits), address = 0x38, bitOffset = 0)
  val reg_K = ctrl.createReadAndWrite(UInt(64 bits), address = 0x40, bitOffset = 0)

  val hbmBaseAddressX_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x10, bitOffset = 0)
  val hbmBaseAddressW_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x18, bitOffset = 0)
  val hbmBaseAddressY_reg = ctrl.createReadAndWrite(UInt(48 bits), address = 0x20, bitOffset = 0)
  val hbmInstrAddress     = ctrl.createReadAndWrite(UInt(48 bits), address = 0x28, bitOffset = 0)
  //val instr_size = ctrl.createReadAndWrite(UInt(64 bits), address = 0x48, bitOffset = 0)
  


  // Derived stride values
  val PARENT_ROW_STRIDE   = reg_N * U(BYTES_PER_Y_ELEMENT)
  val PARENT_ROW_STRIDE_X = reg_K * U(conf.XdataBits / 8)
  val PARENT_ROW_STRIDE_W = reg_N * U(conf.WdataBits / 8)

  // Local buffers 

  val ppBuf   = new PingPongBuffer(conf)
  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = conf.INST_COUNT)
  val varBank = Vec(Reg(UInt(32 bits)) init(0), NUM_VARS)


  // Global counters

  val pc              = Counter(conf.INST_COUNT) 
  val cnt_instr_beats = Counter(TOTAL_INSTR_BEATS + 1)
  val writeIdx        = Counter(INSTRUCTIONS_PER_FETCH)
  
  val cnt_y_row     = Counter(conf.M_TILE)
  val cnt_y_col     = Counter(Math.max(1, BEATS_PER_TILE_ROW))
  val cnt_load_cmds = Counter(Math.max(conf.M_TILE, conf.K_TILE) + 1)
  val cnt_load_rsps = Counter(Math.max(conf.M_TILE, conf.K_TILE) + 1)

  val instrCmdSent           = Reg(Bool()) init(False)
  val aw_fired               = RegInit(False)
  val w_fired                = RegInit(False)
  val active_read_base_addr  = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val active_write_base_addr = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val pe_send_mode           = Reg(UInt(2 bits)) init(conf.PE_SINGLE)
  val packVec                = Reg(Vec(Bits(ROW_BITS bits), conf.M_TILE))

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
  ppBuf.io.dataType      := decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth)
  ppBuf.io.writeAddressY := writeAddressY
  ppBuf.io.writeDataY    := resultReg
  ppBuf.io.dataIn.valid  := False
  ppBuf.io.dataIn.payload:= packVec.asBits.resized
  ppBuf.io.readAddress   := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth) 
  ppBuf.io.readAddressY  := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth)
  ppBuf.io.writeEnableY1 := writeEnableY && !writeTarget
  ppBuf.io.writeEnableY2 := writeEnableY && writeTarget

  
  // Top FSM definition
  val fsm = new StateMachine {
    setEncoding(binarySequential)
    val IDLE   = new State with EntryPoint
    val LOAD_INSTR, WAIT_READ_INSTR, WRITE_INSTR, LOAD, CLEAR, STORE, FETCH, WAIT_FETCH, DECODE, EXEC_ASSIGN, EXEC_ADD, EXEC_LOOP,
        EXEC_COPY, DISTRIBUTE, WAIT_DISTRIBUTE, SYNC_PE, SYNC_PE_ROW, WAIT_PE, START_ACCUM, WAIT_ACCUM, READ_REQUEST, READ_CAPTURE, NEXT, DONE = new State
   
    val cnt_store_cmds = Counter(conf.M_TILE + 1)
    val cnt_store_rsps = Counter(conf.M_TILE + 1)

    // AXI Bus Default Assignments
    io.sq_rd.valid            := False
    io.sq_rd.payload.clearAll()
    io.sq_wr.valid            := False
    io.sq_wr.payload.clearAll()
    io.axis_card_send.tdata   := 0
    io.axis_card_send.tkeep   := 0
    io.axis_card_send.tid     := 0
    io.axis_card_send.tlast   := False
    io.axis_card_send.tvalid  := False
    io.axis_card_recv.tready  := False
    io.cq_rd.ready            := True
    io.cq_wr.ready            := True
    
    IDLE.whenIsActive {
        when(ap_start){ goto(LOAD_INSTR) }
    }
    
    LOAD_INSTR.onEntry { instrCmdSent := False }
    LOAD_INSTR.whenIsActive {
      when(cnt_instr_beats.value < TOTAL_INSTR_BEATS) {
        
        io.sq_rd.valid         := !instrCmdSent
        io.sq_rd.last          := True
        io.sq_rd.payload.vaddr := hbmInstrAddress + (cnt_instr_beats.value * (conf.BUS_WIDTH / 8))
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
      // Pipelined Math calculation for base addresses
      val row_val = varBank(decodedInst.arg3.asUInt.resize(log2Up(NUM_VARS)))
      val col_val = varBank(decodedInst.arg4.asUInt.resize(log2Up(NUM_VARS)))

      active_read_base_addr := Mux(isX, 
        hbmBaseAddressX_reg + (row_val.resize(conf.axiConfig.addressWidth) * reg_K.resize(conf.axiConfig.addressWidth) * U(conf.M_TILE)).resize(conf.axiConfig.addressWidth) + (col_val.resize(conf.axiConfig.addressWidth) * U(conf.K_TILE)).resize(conf.axiConfig.addressWidth), 
        hbmBaseAddressW_reg + (row_val.resize(conf.axiConfig.addressWidth) * reg_N.resize(conf.axiConfig.addressWidth) * U(conf.K_TILE)).resize(conf.axiConfig.addressWidth) + (col_val.resize(conf.axiConfig.addressWidth) * U(conf.N_TILE)).resize(conf.axiConfig.addressWidth)
      )

      active_write_base_addr := hbmBaseAddressY_reg + ((row_val.resize(conf.axiConfig.addressWidth) * reg_N.resize(conf.axiConfig.addressWidth) * U(conf.M_TILE)) * U(conf.YdataBits / 8, conf.axiConfig.addressWidth bits)).resize(conf.axiConfig.addressWidth) +
                                (col_val.resize(conf.axiConfig.addressWidth) * U(conf.N_TILE) * U(conf.YdataBits / 8, conf.axiConfig.addressWidth bits)).resize(conf.axiConfig.addressWidth)
      
      switch(decodedInst.opcode) {
        is(0)                   { goto(NEXT) }
        is(conf.ASSIGN)         { goto(EXEC_ASSIGN) }
        is(conf.ADD)            { goto(EXEC_ADD) }
        is(conf.LOOP)           { goto(EXEC_LOOP) }
        is(conf.LOAD_PP)        { goto(LOAD) }
        is(conf.STORE_PP)       { goto(STORE) }
        is(conf.SEND_TO_PE)     { pe_send_mode := conf.PE_SINGLE; goto(DISTRIBUTE) }
        is(conf.SEND_TO_PE_COL) { pe_send_mode := conf.PE_COL; goto(DISTRIBUTE) }
        is(conf.SEND_TO_PE_ROW) { pe_send_mode := conf.PE_ROW; goto(DISTRIBUTE) }
        is(conf.GET_FROM_PE)    { goto(READ_REQUEST) }
        is(conf.SYNC_PE)        { goto(SYNC_PE) }
        is(conf.SYNC_PE_ROW)    { goto(SYNC_PE_ROW) }
        is(conf.WAIT_FINISHED)  { goto(WAIT_PE) }
        is(conf.SEND_TO_ACC)    { goto(START_ACCUM) }
        is(conf.WAIT_ACC)       { goto(WAIT_ACCUM) }
        is(conf.CLEAR_PE)       { goto(CLEAR) }
        is(conf.END)            { goto(DONE) }
        is(conf.COPY)           { goto(EXEC_COPY) }
      }
    }
  
    // Execution states for hardware variables 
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
    
    LOAD.whenIsActive {      
      val totalRows = Mux(isX, U(conf.M_TILE, 32 bits), U(conf.K_TILE, 32 bits))
      val rowStride = Mux(isX, PARENT_ROW_STRIDE_X.resize(conf.axiConfig.addressWidth), PARENT_ROW_STRIDE_W.resize(conf.axiConfig.addressWidth))

      io.sq_rd.valid         := (cnt_load_cmds.value < totalRows)
      io.sq_rd.last          := True
      io.sq_rd.payload.vaddr := active_read_base_addr + (cnt_load_cmds.value.resize(conf.axiConfig.addressWidth) * rowStride).resize(conf.axiConfig.addressWidth)
      io.sq_rd.payload.len   := conf.BUS_WIDTH / 8

      when(io.sq_rd.fire) { cnt_load_cmds.increment() }

      io.axis_card_recv.tready := True 
      ppBuf.io.dataIn.valid    := False

      when(io.axis_card_recv.tvalid) {
        packVec(cnt_load_rsps.value.resized) := io.axis_card_recv.tdata(ROW_BITS - 1 downto 0)
        cnt_load_rsps.increment()
      }
      
      when(cnt_load_rsps.value === totalRows) {
        ppBuf.io.dataIn.valid := True 
        when(ppBuf.io.dataIn.ready) { 
          goto(NEXT)
          cnt_load_cmds.clear()
          cnt_load_rsps.clear()
        }
      }
    }  

    STORE.onEntry {
      aw_fired := False
      w_fired  := False
    }
   
    STORE.whenIsActive {
      val isLastCmd = cnt_store_cmds.value >= conf.M_TILE
      
      val rowOffset = (cnt_y_row.value.resize(48) * PARENT_ROW_STRIDE.resize(48)).resize(48)
      val colOffset = (cnt_y_col.value.resize(48) * U(conf.BUS_WIDTH / 8, 48 bits)).resize(48)

      val vaddr_full = active_write_base_addr + rowOffset + colOffset
      io.sq_wr.valid         := !isLastCmd && !aw_fired
      io.sq_wr.last          := True
      io.sq_wr.payload.vaddr := vaddr_full
      io.sq_wr.payload.len   := conf.BUS_WIDTH / 8 
      io.sq_wr.payload.pid   := 0
      
      io.axis_card_send.tvalid := !isLastCmd && !w_fired
      io.axis_card_send.tlast  := True
      io.axis_card_send.tid    := 0

      when(io.sq_wr.fire) { aw_fired := True }
      when(io.axis_card_send.tready && io.axis_card_send.tvalid) { w_fired := True }

      val aw_done = aw_fired || io.sq_wr.fire
      val w_done  = w_fired || (io.axis_card_send.tready && io.axis_card_send.tvalid)

      when(!isLastCmd && aw_done && w_done) { 
        cnt_store_cmds.increment()
        cnt_y_col.increment()
        when(cnt_y_col.willOverflowIfInc) { cnt_y_row.increment() }
        aw_fired := False
        w_fired  := False
      }
    
      val bitsPerRow = conf.N_TILE * conf.YdataBits
      val y_chunks   = resultReg.subdivideIn(bitsPerRow bits)
      val idxWidth   = log2Up(conf.M_TILE)
      val safe_idx   = Mux(isLastCmd, U(0, idxWidth bits), cnt_store_cmds.value.resize(idxWidth bits))
      
      val current_row_data    = y_chunks(safe_idx)
      io.axis_card_send.tdata := current_row_data.resize(512) 
      val base_mask           = (BigInt(1) << (bitsPerRow / 8)) - 1
      io.axis_card_send.tkeep := B(base_mask, 64 bits)

      when(io.cq_wr.valid) { cnt_store_rsps.increment() }
      
      when(cnt_store_rsps.value >= conf.M_TILE) { 
         goto(NEXT) 
         cnt_store_cmds.clear()
         cnt_store_rsps.clear()
         cnt_y_row.clear()
         cnt_y_col.clear()
      }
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
    WAIT_PE.whenIsActive{ when(array_computeDone(target_row)(target_col)) { goto(NEXT) } }
    START_ACCUM.whenIsActive{ startAccumulate(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))) := True; goto(NEXT) }
    WAIT_ACCUM.whenIsActive{ val target_row = decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)); when(pipelined_accum_done(target_row)) { goto(NEXT) } }
    READ_REQUEST.whenIsActive { goto(READ_CAPTURE) }
    READ_CAPTURE.whenIsActive { resultReg := final_readback_bus; goto(NEXT) }
    
    DONE.whenIsActive{ 
      // Fully clear ALL runtime registers to prep for the next testbench test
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
  debug_load_cmds   := cnt_load_cmds.value.resized
  debug_load_rsps   := cnt_load_rsps.value.resized
  debug_fsm_state   := 0 // Default fallback

  // ILA DEBUG SIGNALS
  io.ap_start := ap_start
  fsm.postBuild{ io.fsm_stateReg := fsm.stateReg.asBits }
  
  io.reg_M               := reg_M
  io.reg_N               := reg_N
  io.reg_K               := reg_K
  io.hbmBaseAddressX_reg := hbmBaseAddressX_reg
  io.hbmBaseAddressW_reg := hbmBaseAddressW_reg
  io.hbmBaseAddressY_reg := hbmBaseAddressY_reg
  io.hbmInstrAddress     := hbmInstrAddress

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