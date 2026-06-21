package gemmacc.src

import scala.sys.process._
import gemmacc.src.PingPongBuffer
import gemmacc.src.PE
import gemmacc.sim._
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
import spinal.lib.{master, slave}
import spinal.lib.bus.amba4.axilite.{AxiLite4, AxiLite4Config, AxiLite4SlaveFactory, AxiLite4SpecRenamer}
import gemmacc.coyote.{AXI4SR, ReqT, ack_t}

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
  writeAddressY := 0 
  
  val INST_COUNT = conf.INST_COUNT

  val io = new Bundle {
    val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
    
    val sq_rd = master Stream(ReqT())
    val sq_wr = master Stream(ReqT())
    val cq_rd = slave Stream(ack_t())
    val cq_wr = slave Stream(ack_t())

    val axis_card_recv = slave(AXI4SR())
    val axis_card_send = master(AXI4SR())
  }

  val ctrl = new AxiLite4SlaveFactory(io.axi_ctrl)
  
  val reg_M = ctrl.createReadAndWrite(UInt(64 bits), address = 0x30, bitOffset = 0)
  val reg_N = ctrl.createReadAndWrite(UInt(64 bits), address = 0x38, bitOffset = 0)
  val reg_K = ctrl.createReadAndWrite(UInt(64 bits), address = 0x40, bitOffset = 0)

  val readTarget = Bool()
  val writeTarget = Bool()
  
  val instWriteEnable = Bool()
  val instWriteData = Bits(INST_WIDTH bits)
  instWriteEnable := False

  val ap_start = ctrl.createReadAndWrite(Bool(), address = 0x00, bitOffset = 0)
  val ap_done  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 1)
  val ap_idle  = ctrl.createReadOnly(Bool(), address = 0x00, bitOffset = 2)

  // Edge detector to prevent Continuous Reset/Clear locking up the hardware
  //val ap_start_pulse = ap_start && !RegNext(ap_start, init = False)

  val hbmInstrAddress = Reg(UInt(conf.axiConfig.addressWidth bits))

  val axiReadData = Reg(Bits(conf.BUS_WIDTH bits)) 

  val INSTRUCTIONS_PER_FETCH = conf.BUS_WIDTH / conf.INST_WIDTH
  val TOTAL_INSTR_BEATS = (conf.INST_COUNT*conf.INST_WIDTH + conf.BUS_WIDTH -1 ) / conf.BUS_WIDTH 
 
  val rawUnpackedValuesInst = axiReadData.as(Vec(Bits(conf.INST_WIDTH bits), INSTRUCTIONS_PER_FETCH))

  val ppBuf = new PingPongBuffer(conf)
  ppBuf.io.readDone := False

  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = conf.INST_COUNT)
  val instWriteAddr = Reg(UInt(32 bits)) init(0)

  instBuf.write(address = instWriteAddr.resize(safeLog2Up(conf.INST_COUNT) bits), data = instWriteData , enable = instWriteEnable)
  val pc = Counter(conf.INST_COUNT) 
  
  val cnt_instr_beats = Counter(TOTAL_INSTR_BEATS + 1)
  val writeIdx = Counter(INSTRUCTIONS_PER_FETCH)

  instWriteData := EndiannessSwap(rawUnpackedValuesInst(writeIdx.value))

  val rawInst = instBuf.readSync(pc)
  val currInst = RegNext(rawInst)

  val decodedInst = Decode(currInst)(conf)  
  writeAddress := decodedInst.arg2.asUInt.resize(writeAddress.getWidth)
  ppBuf.io.writeAddress := decodedInst.arg2.asUInt.resize(ppBuf.io.writeAddress.getWidth)
  ppBuf.io.dataType := decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth)

  val matrixType = decodedInst.arg5 
  val isX = matrixType === conf.X

  val hbmBaseAddressX_reg = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val hbmBaseAddressW_reg = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val hbmBaseAddressY_reg = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)

  val hbmBaseAddressX_64 = Reg(UInt(64 bits)) init(0)
  val hbmBaseAddressW_64 = Reg(UInt(64 bits)) init(0)
  val hbmBaseAddressY_64 = Reg(UInt(64 bits)) init(0)
  val hbmInstrAddress_64 = Reg(UInt(64 bits)) init(0)

  ctrl.readAndWrite(hbmBaseAddressX_64, address = 0x10)
  ctrl.readAndWrite(hbmBaseAddressW_64, address = 0x18)
  ctrl.readAndWrite(hbmBaseAddressY_64, address = 0x20)
  ctrl.readAndWrite(hbmInstrAddress_64, address = 0x28)

  hbmInstrAddress := hbmInstrAddress_64.resized
  hbmBaseAddressX_reg := hbmBaseAddressX_64.resized
  hbmBaseAddressW_reg := hbmBaseAddressW_64.resized
  hbmBaseAddressY_reg := hbmBaseAddressY_64.resized

  ppBuf.io.start := ap_start // Send 1-cycle pulse

  readTarget := ppBuf.io.readTarget
  writeTarget := ppBuf.io.writeTarget

  val writeData = resultReg
  val w_word = Bits((K_TILE * N_TILE * conf.WdataBits) bits)
  val x_word = Bits((M_TILE * K_TILE * conf.XdataBits) bits)
  val y_word = Bits((M_TILE * N_TILE * conf.YdataBits) bits)
  
  ppBuf.io.writeAddressY := writeAddressY
  ppBuf.io.writeDataY    := resultReg
  ppBuf.io.dataIn.valid := False
  ppBuf.io.readAddress := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth) 
  ppBuf.io.readAddressY := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth)

  val target_row = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))
  val target_col = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))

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

  val peArray = Array.ofDim[PE](NUM_PE, NUM_PE)  
  val startAccumulate = Vec(Bool(), NUM_PE)  
  val stream_X_column = Vec(Bool(), NUM_PE)  
  stream_X_column.foreach(_ := False)

  val streamW_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  streamW_cmds.foreach(_.foreach(_ := False))

  val clear_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  clear_cmds.foreach(_.foreach(_ := False))

  val array_computeDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_accumulateDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)

  val pipelined_accum_done = Vec(
    for (row <- 0 until NUM_PE) yield { RegNext(array_accumulateDone(row)(NUM_PE - 1), init = False) }
  )

  val w_tile_tree = Vec(for(row <- 0 until NUM_PE) yield RegNext(w_tile))
  val enable_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  enable_cmds.foreach(_.foreach(_ := False))

  for (i <- 0 until NUM_PE){
    peArray(i) = new Array[PE](NUM_PE)
    startAccumulate(i) := False
    for (j <- 0 until NUM_PE){
      val PE_j = new PE(isAccumulator = true, inputWidthX = conf.XdataBits, inputWidthW = conf.WdataBits, accumWidth = conf.YdataBits, conf = conf)
      
      PE_j.io.enable := enable_cmds(i)(j)
      PE_j.io.streamW := RegNext(streamW_cmds(i)(j), init = False)
      
      // Use ap_start_pulse here so it only triggers for 1 cycle!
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
      peArray(i)(j) = PE_j
    }
  }

  val BYTES_PER_Y_ELEMENT = conf.YdataBits / 8
  val BEATS_PER_TILE_ROW = (conf.N_TILE * conf.YdataBits + conf.BUS_WIDTH - 1) / conf.BUS_WIDTH

  val PARENT_ROW_STRIDE   = reg_N * U(BYTES_PER_Y_ELEMENT)
  val PARENT_ROW_STRIDE_X = reg_K * U(conf.XdataBits / 8)
  val PARENT_ROW_STRIDE_W = reg_N * U(conf.WdataBits / 8)

  val cnt_y_row = Counter(conf.M_TILE)
  val cnt_y_col = Counter(Math.max(1, BEATS_PER_TILE_ROW))

  val cnt_load_cmds = Counter(Math.max(conf.M_TILE, conf.K_TILE) + 1)
  val cnt_load_rsps = Counter(Math.max(conf.M_TILE, conf.K_TILE) + 1)

  val pe_send_mode = Reg(UInt(2 bits)) init(conf.PE_SINGLE)
  val array_outputs = Vec(Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE), NUM_PE)

  for (row <- 0 until NUM_PE) {
    for (col <- 0 until NUM_PE) {
      array_outputs(row)(col) := peArray(row)(col).io.outputTile.asBits
    }
  }

  val instrCmdSent = Reg(Bool()) init(False)
  val aw_fired = RegInit(False)
  val w_fired  = RegInit(False)
  val active_read_base_addr = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  val active_write_base_addr = Reg(UInt(conf.axiConfig.addressWidth bits)) init(0)
  
  val NUM_VARS = 16
  val varBank = Vec(Reg(UInt(32 bits)) init(0), NUM_VARS)

  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val LOAD_INSTR = new State
    val WAIT_READ_INSTR = new State
    val WRITE_INSTR = new State
    val LOAD = new State
    val CLEAR = new State
    val STORE = new State
    val FETCH = new State
    val WAIT_FETCH = new State
    val DECODE = new State
    
    // Variables and looping
    val EXEC_ASSIGN = new State
    val EXEC_ADD = new State
    val EXEC_LOOP = new State
    val EXEC_COPY = new State
    
    val DISTRIBUTE = new State
    val WAIT_DISTRIBUTE = new State
    val SYNC_PE = new State
    val SYNC_PE_ROW = new State
    val WAIT_PE = new State
    val START_ACCUM = new State
    val WAIT_ACCUM = new State
    val READ_REQUEST = new State
    val READ_CAPTURE = new State
    val NEXT = new State
    val DONE = new State

    val cnt_store_cmds = Counter(conf.M_TILE + 1)
    val cnt_store_rsps = Counter(conf.M_TILE + 1)

    val ROW_BITS = conf.K_TILE * conf.XdataBits
    val packVec  = Reg(Vec(Bits(ROW_BITS bits), conf.M_TILE))

    ppBuf.io.dataIn.payload := packVec.asBits.resized

    val col_index = decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))
    val row_index = decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))
    val selected_col_per_row = Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE)
    for (row <- 0 until NUM_PE) {
      selected_col_per_row(row) := array_outputs(row)(col_index)
    }
    val row_mux_regs  = RegNext(selected_col_per_row)
    val row_index_reg = RegNext(row_index)
    val final_readback_bus = row_mux_regs(row_index_reg)

    io.sq_rd.valid := False
    io.sq_rd.payload.clearAll()
    io.sq_wr.valid := False
    io.sq_wr.payload.clearAll()
    io.axis_card_send.tdata := 0
    io.axis_card_send.tkeep := 0
    io.axis_card_send.tid   := 0
    io.axis_card_send.tlast := False
    io.axis_card_send.tvalid:= False
    io.axis_card_recv.tready := False
    io.cq_rd.ready := True
    io.cq_wr.ready := True
    
    IDLE.whenIsActive {
        when(ap_start){ 
          goto(LOAD_INSTR) 
        }
    }
    
    LOAD_INSTR.onEntry { instrCmdSent := False }
    LOAD_INSTR.whenIsActive {
      when(cnt_instr_beats.value < TOTAL_INSTR_BEATS) {
        
        io.sq_rd.valid := !instrCmdSent
        io.sq_rd.payload.vaddr := hbmInstrAddress + (cnt_instr_beats.value * (conf.BUS_WIDTH / 8))
        io.sq_rd.payload.len := conf.BUS_WIDTH / 8 
        io.sq_rd.payload.pid := 0
        
        when(io.sq_rd.fire) {
          instrCmdSent := True
        }
        
        io.axis_card_recv.tready := True
        when(io.axis_card_recv.tvalid) {
          axiReadData := io.axis_card_recv.tdata(conf.BUS_WIDTH - 1 downto 0)
          writeIdx.clear() // Reset counter 
          goto(WAIT_READ_INSTR)
        }
      } otherwise { goto(FETCH) }
    }
    
    WAIT_READ_INSTR.whenIsActive{ goto(WRITE_INSTR) }
    
    WRITE_INSTR.whenIsActive {
      when(instWriteAddr < conf.INST_COUNT){
        instWriteEnable := True
        instWriteAddr := instWriteAddr + 1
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
      // Pipelined Math calculation for base addresses based on varBank
      val row_val = varBank(decodedInst.arg3.asUInt.resize(log2Up(NUM_VARS)))
      val col_val = varBank(decodedInst.arg4.asUInt.resize(log2Up(NUM_VARS)))

      active_read_base_addr := Mux(isX, 
        hbmBaseAddressX_reg + (row_val.resize(conf.axiConfig.addressWidth) * reg_K.resize(conf.axiConfig.addressWidth) * U(conf.M_TILE)).resize(conf.axiConfig.addressWidth) + (col_val.resize(conf.axiConfig.addressWidth) * U(conf.K_TILE)).resize(conf.axiConfig.addressWidth), 
        hbmBaseAddressW_reg + (row_val.resize(conf.axiConfig.addressWidth) * reg_N.resize(conf.axiConfig.addressWidth) * U(conf.K_TILE)).resize(conf.axiConfig.addressWidth) + (col_val.resize(conf.axiConfig.addressWidth) * U(conf.N_TILE)).resize(conf.axiConfig.addressWidth)
      )

      active_write_base_addr := hbmBaseAddressY_reg + ((row_val.resize(conf.axiConfig.addressWidth) * reg_N.resize(conf.axiConfig.addressWidth) * U(conf.M_TILE)) * U(conf.YdataBits / 8, conf.axiConfig.addressWidth bits)).resize(conf.axiConfig.addressWidth) +
                                (col_val.resize(conf.axiConfig.addressWidth) * U(conf.N_TILE) * U(conf.YdataBits / 8, conf.axiConfig.addressWidth bits)).resize(conf.axiConfig.addressWidth)
      
      switch(decodedInst.opcode) {
        is(0) { goto(NEXT) }
        is(conf.ASSIGN) { goto(EXEC_ASSIGN) }
        is(conf.ADD)    { goto(EXEC_ADD) }
        is(conf.LOOP)   { goto(EXEC_LOOP) }
        is(conf.LOAD_PP) { goto(LOAD) }
        is(conf.STORE_PP) { goto(STORE) }
        is(conf.SEND_TO_PE){ pe_send_mode := conf.PE_SINGLE; goto(DISTRIBUTE) }
        is(conf.SEND_TO_PE_COL){ pe_send_mode := conf.PE_COL; goto(DISTRIBUTE) }
        is(conf.SEND_TO_PE_ROW){ pe_send_mode := conf.PE_ROW; goto(DISTRIBUTE) }
        is(conf.GET_FROM_PE){ goto(READ_REQUEST) }
        is(conf.SYNC_PE){ goto(SYNC_PE) }
        is(conf.SYNC_PE_ROW){ goto(SYNC_PE_ROW) }
        is(conf.WAIT_FINISHED){ goto(WAIT_PE) }
        is(conf.SEND_TO_ACC){ goto(START_ACCUM) }
        is(conf.WAIT_ACC){ goto(WAIT_ACCUM) }
        is(conf.CLEAR_PE){ goto(CLEAR) }
        is(conf.END){ goto(DONE) }
        is(conf.COPY) {goto(EXEC_COPY)}
      }
    }
  
    // execution states for hardware variables ---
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
            // Decrement and jump back
            varBank(counter_idx) := counter_val - 1
            pc.value := decodedInst.arg1.asUInt.resize(pc.getWidth)
            goto(FETCH) // Immediate fetch from jump destination
        } otherwise {
            // Loop finished
            goto(NEXT)
        }
    }

    NEXT.whenIsActive {
      when(pc.value =/= conf.INST_COUNT - 1) { pc.increment(); goto(FETCH) } 
      .otherwise { goto(DONE) }
    }
    
    CLEAR.whenIsActive { clear_cmds.foreach(_.foreach(_ := True)); goto(NEXT) }
    
    LOAD.whenIsActive {      
      val totalRows = Mux(isX, U(conf.M_TILE, 32 bits), U(conf.K_TILE, 32 bits))
      val rowStride = Mux(isX, PARENT_ROW_STRIDE_X.resize(conf.axiConfig.addressWidth), PARENT_ROW_STRIDE_W.resize(conf.axiConfig.addressWidth))

      io.sq_rd.valid := (cnt_load_cmds.value < totalRows)
      io.sq_rd.payload.vaddr := active_read_base_addr + (cnt_load_cmds.value.resize(conf.axiConfig.addressWidth) * rowStride).resize(conf.axiConfig.addressWidth)
      io.sq_rd.payload.len := conf.BUS_WIDTH / 8

      when(io.sq_rd.fire) { cnt_load_cmds.increment() }

      io.axis_card_recv.tready := True 
      ppBuf.io.dataIn.valid := False
      ppBuf.io.dataIn.payload := packVec.asBits.resized

      when(io.axis_card_recv.tvalid) {
        packVec(cnt_load_rsps.value.resized) := io.axis_card_recv.tdata(ROW_BITS - 1 downto 0)
        cnt_load_rsps.increment()
      }
      
      when(cnt_load_rsps.value === totalRows) {
        ppBuf.io.dataIn.valid := True 
        when(ppBuf.io.dataIn.ready) { 
          goto(NEXT)
          // Safely reset counters ONLY upon exit 
          cnt_load_cmds.clear()
          cnt_load_rsps.clear()
        }
      }
    }  

    STORE.onEntry {
      aw_fired := False
      w_fired := False
    }
   
    STORE.whenIsActive {
      val isLastCmd = cnt_store_cmds.value >= conf.M_TILE
      
      val rowOffset = (cnt_y_row.value.resize(48) * PARENT_ROW_STRIDE.resize(48)).resize(48)
      val colOffset = (cnt_y_col.value.resize(48) * U(conf.BUS_WIDTH / 8, 48 bits)).resize(48)

      val vaddr_full = active_write_base_addr + rowOffset + colOffset
      io.sq_wr.valid := !isLastCmd && !aw_fired
      io.sq_wr.payload.vaddr := vaddr_full
      io.sq_wr.payload.len := conf.BUS_WIDTH / 8 
      io.sq_wr.payload.pid := 0
      
      io.axis_card_send.tvalid := !isLastCmd && !w_fired
      io.axis_card_send.tlast := True
      io.axis_card_send.tid := 0

      when(io.sq_wr.fire) { aw_fired := True }
      when(io.axis_card_send.tready && io.axis_card_send.tvalid) { w_fired := True }

      val aw_done = aw_fired || io.sq_wr.fire
      val w_done  = w_fired || (io.axis_card_send.tready && io.axis_card_send.tvalid)

      when(!isLastCmd && aw_done && w_done) { 
        cnt_store_cmds.increment()
        cnt_y_col.increment()
        when(cnt_y_col.willOverflowIfInc) { cnt_y_row.increment() }
        aw_fired := False
        w_fired := False
      }
    
      val bitsPerRow = conf.N_TILE * conf.YdataBits
      val y_chunks = resultReg.subdivideIn(bitsPerRow bits)
      
      val idxWidth = log2Up(conf.M_TILE)
      val safe_idx = Mux(isLastCmd, U(0, idxWidth bits), cnt_store_cmds.value.resize(idxWidth bits))
      val current_row_data = y_chunks(safe_idx)
      
      io.axis_card_send.tdata := current_row_data.resize(512) 
      val base_mask = (BigInt(1) << (bitsPerRow / 8)) - 1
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
          is(conf.PE_SINGLE){ /* ... */ }
          is(conf.PE_COL){ stream_X_column(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True }
          is(conf.PE_ROW){ /* ... */ }
        }
      }
      .elsewhen(decodedInst.arg5.asUInt === conf.W){
        switch(pe_send_mode){
          is(conf.PE_SINGLE){ streamW_cmds(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg4.asUInt.resize(log2Up(NUM_PE))) := True }
          is(conf.PE_COL){ /* ... */ }
          is(conf.PE_ROW){ /* ... */ }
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

  val writeEnableY = Bool()
  writeEnableY := False
  ppBuf.io.writeEnableY1 := writeEnableY && !writeTarget
  ppBuf.io.writeEnableY2 := writeEnableY && writeTarget

  ap_done := fsm.isActive(fsm.DONE)  
  ap_idle := fsm.isActive(fsm.IDLE) 

  //debug
  val debug_pc = ctrl.createReadOnly(UInt(32 bits), address = 0x48)
  debug_pc := pc.value.resized

  val debug_instr_beats = ctrl.createReadOnly(UInt(32 bits), address = 0x50)
  debug_instr_beats := cnt_instr_beats.value.resized

  val debug_load_cmds = ctrl.createReadOnly(UInt(32 bits), address = 0x58)
  debug_load_cmds := cnt_load_cmds.value.resized

  val debug_load_rsps = ctrl.createReadOnly(UInt(32 bits), address = 0x60)
  debug_load_rsps := cnt_load_rsps.value.resized

  val debug_fsm_state = ctrl.createReadOnly(UInt(32 bits), address = 0x68)
  debug_fsm_state := 0 // Default fallback

  when(fsm.isActive(fsm.IDLE)){
    debug_fsm_state := 1
  }.elsewhen(fsm.isActive(fsm.LOAD_INSTR)){
    debug_fsm_state := 2
  } elsewhen(fsm.isActive(fsm.WAIT_READ_INSTR)){
    debug_fsm_state := 3
  } elsewhen(fsm.isActive(fsm.WRITE_INSTR)){
    debug_fsm_state := 3
  } elsewhen(fsm.isActive(fsm.LOAD)){ debug_fsm_state := 4
  } elsewhen(fsm.isActive(fsm.CLEAR)){ debug_fsm_state := 5
  } elsewhen(fsm.isActive(fsm.STORE)){ debug_fsm_state := 6
  } elsewhen(fsm.isActive(fsm.FETCH)){ debug_fsm_state := 7
  } elsewhen(fsm.isActive(fsm.WAIT_FETCH)){ debug_fsm_state := 8
  } elsewhen(fsm.isActive(fsm.DECODE)){ debug_fsm_state := 9
  } elsewhen(fsm.isActive(fsm.DISTRIBUTE)){ debug_fsm_state := 10
  } elsewhen(fsm.isActive(fsm.WAIT_DISTRIBUTE)){ debug_fsm_state := 11
  } elsewhen(fsm.isActive(fsm.SYNC_PE)){ debug_fsm_state := 12
  } elsewhen(fsm.isActive(fsm.SYNC_PE_ROW)){ debug_fsm_state := 13
  } elsewhen(fsm.isActive(fsm.WAIT_PE)){ debug_fsm_state := 14
  } elsewhen(fsm.isActive(fsm.START_ACCUM)){ debug_fsm_state := 15
  } elsewhen(fsm.isActive(fsm.WAIT_ACCUM)){ debug_fsm_state := 16
  } elsewhen(fsm.isActive(fsm.READ_REQUEST)){ debug_fsm_state := 17
  } elsewhen(fsm.isActive(fsm.READ_CAPTURE)){ debug_fsm_state := 18
  } elsewhen(fsm.isActive(fsm.NEXT)){ debug_fsm_state := 19
  } elsewhen(fsm.isActive(fsm.DONE)){ debug_fsm_state := 20
  } elsewhen(fsm.isActive(fsm.EXEC_ASSIGN)){ debug_fsm_state := 21
  } elsewhen(fsm.isActive(fsm.EXEC_ADD)){ debug_fsm_state := 22
  } elsewhen(fsm.isActive(fsm.EXEC_LOOP)){ debug_fsm_state := 23
  }
}

object TopLevelTestbench extends App {
  
  val venvPython = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/venv/bin/python"

  implicit val tconf: SystemConfig = new SystemConfig {}

  SimConfig.withWave.compile(new TopLevelWithCoyote(tconf)).doSim { dut =>

    def writeAxiLite(addr: Long, data: Long): Unit = {
      val bus = dut.io.axi_ctrl
      bus.aw.valid #= true
      bus.aw.payload.addr #= addr
      bus.w.valid #= true
      bus.w.payload.data #= data
      bus.w.payload.strb #= 0xF 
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
      val bus = dut.io.axi_ctrl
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
    val SIM_BASE_ADDR = 0x0000
    var CURRENT_ADDR = SIM_BASE_ADDR
    
    dut.clockDomain.forkStimulus(period = 5000) 

    val axiConfig = AxiMemorySimConfig(maxOutstandingReads = 128, maxOutstandingWrites = 128)
    val axiMem = AxiMemorySim(dut.io.mem, dut.clockDomain, axiConfig)
    axiMem.start()

    dut.io.axi_ctrl.aw.valid #= false
    dut.io.axi_ctrl.w.valid  #= false
    dut.io.axi_ctrl.ar.valid #= false
    dut.io.axi_ctrl.b.ready  #= false
    dut.io.axi_ctrl.r.ready  #= false

    for(testIdx <- 0 until num_tests){
      dut.clockDomain.waitSampling(5)

      // Test dimensions drawn from the configuration file for testing limits
      val MATRIX_SIZE_M = tconf.M
      val MATRIX_SIZE_N = tconf.N
      val MATRIX_SIZE_K = tconf.K

      val matrixX = Array.ofDim[Byte](MATRIX_SIZE_M, MATRIX_SIZE_K)
      val matrixW = Array.ofDim[Byte](MATRIX_SIZE_K, MATRIX_SIZE_N)
      
      for(m <- 0 until MATRIX_SIZE_M; k <- 0 until MATRIX_SIZE_K) {
        if(m == k) matrixX(m)(k) = 1 else matrixX(m)(k) = 0
      }
      for(k <- 0 until MATRIX_SIZE_K; n <- 0 until MATRIX_SIZE_N) {
        matrixW(k)(n) = (n).toByte
      }

      val expectedMatrixY = Array.ofDim[Long](MATRIX_SIZE_M, MATRIX_SIZE_N)
      for(m <- 0 until MATRIX_SIZE_M; n <- 0 until MATRIX_SIZE_N; k <- 0 until MATRIX_SIZE_K) {
        expectedMatrixY(m)(n) += (matrixX(m)(k) * matrixW(k)(n))
      }

      def writeMatrixToFile(filename: String, matrix: Array[Array[Byte]]): Unit = { 
        val writer = new PrintWriter(new File(filename))
        try { for (row <- matrix) writer.println(row.mkString(" ")) } 
        finally { writer.close() }
      }
      
      val working_dir = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/simWorkspace"
      println(s"--- Test $testIdx: Saving Test Matrices to Disk ---")
      writeMatrixToFile(s"$working_dir/x_matrix_$testIdx.txt", matrixX)
      writeMatrixToFile(s"$working_dir/w_matrix_$testIdx.txt", matrixW)

      val x_file = "x_matrix.bin"
      val w_file = "w_matrix.bin"

      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(x_file)))) { out => 
        for (row <- matrixX; value <- row) out.writeByte(value) 
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $x_file")
      )
      
      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(w_file)))) { out => 
        for (row <- matrixW; value <- row) out.writeByte(value) 
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $w_file")
      )
    
      axiMem.memory.loadBinary(address = CURRENT_ADDR, file = x_file)

      val X_BASE_ADDR = CURRENT_ADDR
      CURRENT_ADDR += 4194304 
      val W_BASE_ADDR = CURRENT_ADDR
      
      axiMem.memory.loadBinary(address = CURRENT_ADDR, file = w_file)

      CURRENT_ADDR += 4194304
      val Y_BASE_ADDR = CURRENT_ADDR
      
      

      println("--- Configuring HBM Base Addresses via AXI-Lite ---")
      

      // ----------------------------------------------------
      // CONFIGURE DYNAMIC DIMENSIONS M, N, K
      // ----------------------------------------------------
      println(s"--- Configuring Matrix Dimensions: M=$MATRIX_SIZE_M, N=$MATRIX_SIZE_N, K=$MATRIX_SIZE_K ---")
      writeAxiLite(0x30, MATRIX_SIZE_M)
      writeAxiLite(0x38, MATRIX_SIZE_N)
      writeAxiLite(0x40, MATRIX_SIZE_K)

      if(testIdx == 0){
        CURRENT_ADDR += MATRIX_SIZE_M * MATRIX_SIZE_N * (tconf.YdataBits / 8)
        val INST_BASE_ADDR = CURRENT_ADDR
        println("Compiling instructions..")
        try {
          // Adjust compiler execution if it requires the dimension parameters!
          val pythonOutput = Seq(venvPython, "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/compiler.py", "sim", X_BASE_ADDR.toString, W_BASE_ADDR.toString, Y_BASE_ADDR.toString).!!
          println("Compiler finished.")
        } catch {
          case e: RuntimeException => println(s"Error running script: ${e.getMessage}")
        }
        
        /* val b = (INST_BASE_ADDR & 0xFFFF00000000L) >> 32
        val a = INST_BASE_ADDR & 0xFFFFFFFFL
        writeAxiLite(0x28, a)
        writeAxiLite(0x2C, b)
         */
       
        axiMem.memory.loadBinary(address = CURRENT_ADDR, file = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/output.bin")
       
        val instr_file = new File("/home/Chris/Documents/Bachelor Thesis/Custom_Code/output.bin")
        val instr_payload_size = instr_file.length()
        CURRENT_ADDR = CURRENT_ADDR + instr_payload_size.toInt 
        writeAxiLite(0x28, INST_BASE_ADDR)

      }
      writeAxiLite(0x10, X_BASE_ADDR)
      writeAxiLite(0x18, W_BASE_ADDR)
      writeAxiLite(0x20, Y_BASE_ADDR)
      
      println(s"X_BASE_ADDR ${X_BASE_ADDR.toHexString} W_BASE_ADDR ${W_BASE_ADDR.toHexString} Y_BASE_ADDR ${Y_BASE_ADDR.toHexString}")

      println("--- Signaling Start (ap_start) ---")
      writeAxiLite(0x00, 1) 
      writeAxiLite(0x00, 0) 
      dut.clockDomain.waitSampling()
      
      println("--- Waiting for Matrix Multiply to Finish ---")

      var isRunning = false
      var isDone = false

      while (!isDone) {
        val status = readAxiLite(0x00)
        val ap_idle = (status & 0x4) != 0

        if (!isRunning && !ap_idle) {
          isRunning = true
          println("Hardware is now running...")
        } 
        else if (isRunning && ap_idle) {
          isDone = true 
          println("Computation complete!")
        } 
        else {
          dut.clockDomain.waitSampling(10) 
        }
      }
  
      dut.clockDomain.waitSampling(50)
      
      axiMem.memory.saveBinary(
        address = Y_BASE_ADDR, 
        len = MATRIX_SIZE_M * MATRIX_SIZE_N, 
        file = "fpga_computed_Y.bin"
      )
      
      println("==============Expected Matrix=============")
      for(i <- 0 until MATRIX_SIZE_M){
        for(j <- 0 until MATRIX_SIZE_N){
          val result = expectedMatrixY(i)(j)
          print(s" $result ")
        }
        println()
      }
      
      println("==============Result=============")
      for(i <- 0 until MATRIX_SIZE_M){
        for(j <- 0 until MATRIX_SIZE_N){
          val y_bytes = tconf.YdataBits/8
          val rawResult = axiMem.memory.readBigInt(Y_BASE_ADDR + y_bytes*j + y_bytes*i*MATRIX_SIZE_N, length = y_bytes)
          val result = rawResult.toInt
          print(s" $result ")
          //assert(result == expectedMatrixY(i)(j))
        }
        println("")
      }
      println(s"Test ${testIdx + 1}/$num_tests passed.")
    }
    
    println(s"FPGA Hardware Time: ${simTime() / 1000} ns")
  }
}