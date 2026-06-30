package gemmacc.src
  import gemmacc.src.PingPongBuffer
  import gemmacc.src.PE
  import gemmacc.sim._
  import spinal.core._
  import spinal.lib._
  import spinal.lib.fsm._
  import spinal.lib.bus.amba4.axi._
  import spinal.lib.{master, slave}
  import spinal.lib.bus.amba4.axilite.{AxiLite4, AxiLite4Config, AxiLite4SlaveFactory}
  import gemmacc.coyote.{AXI4SR, ReqT, ack_t}
  import gemmacc.{SystemConfig, OpCodes, Decode}

  class TopLevel(conf: SystemConfig, opcodes: OpCodes) extends Component {

    def safeLog2Up(value: Int): Int = Math.max(1, log2Up(value))

  // CONFIG AND CONSTANTS
    val NUM_CHANNELS = conf.NUM_CHANNELS // New constant for Coyote AXI channels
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

  // Calculate the exact number of 512-bit (64-byte) AXI beats required per tile
    val BEATS_X = Math.max(1, TILE_BYTES_X / (conf.BUS_WIDTH / 8))
    val BEATS_W = Math.max(1, TILE_BYTES_W / (conf.BUS_WIDTH / 8))
    val BEATS_Y = Math.max(1, TILE_BYTES_Y / (conf.BUS_WIDTH / 8))

  // IO Definition
    val io = new Bundle {
      val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
      val sq_rd = master Stream (ReqT())
      val sq_wr = master Stream (ReqT())
      val cq_rd = slave Stream (ack_t())
      val cq_wr = slave Stream (ack_t())
      
      // MULTI-CHANNEL UPDATE
      val axis_card_recv = Vec(slave(AXI4SR()), NUM_CHANNELS)
      val axis_card_send = Vec(master(AXI4SR()), NUM_CHANNELS)
    }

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
    val readTarget = Bool()
    val writeTarget = Bool()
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

    val x_flat = x_word.subdivideIn(conf.XdataBits bits).map(_.asUInt)
    val w_flat = w_word.subdivideIn(conf.WdataBits bits).map(_.asUInt)
    val x_tile = Vec(for (m <- 0 until M_TILE) yield { Vec(for (k <- 0 until K_TILE) yield x_flat(m * K_TILE + k)) })
    val w_tile = Vec(for (k <- 0 until K_TILE) yield { Vec(for (n <- 0 until N_TILE) yield w_flat(k * N_TILE + n)) })
    val w_tile_tree = Vec(for (row <- 0 until NUM_PE) yield RegNext(w_tile))

  // PE Grid Instantiation & Wiring
    val peArray = Array.ofDim[PE](NUM_PE, NUM_PE)
    val startAccumulate = Vec(Bool(), NUM_PE)
    val stream_X_column = Vec(Bool(), NUM_PE)
    val streamW_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
    val clear_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
    val enable_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
    val array_computeDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)
    val array_accumulateDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)
    val all_array_computeDone = array_computeDone.asBits.andR

    stream_X_column.foreach(_ := False)
    streamW_cmds.foreach(_.foreach(_ := False))
    clear_cmds.foreach(_.foreach(_ := False))
    enable_cmds.foreach(_.foreach(_ := False))

    for (i <- 0 until NUM_PE) {
      peArray(i) = new Array[PE](NUM_PE)
      startAccumulate(i) := False

      for (j <- 0 until NUM_PE) {
        val PE_j = new PE(
          isAccumulator = true,
          inputWidthX = conf.XdataBits,
          inputWidthW = conf.WdataBits,
          accumWidth = conf.YdataBits,
          conf = conf
        )
        PE_j.io.enable := enable_cmds(i)(j)
        PE_j.io.streamW := RegNext(streamW_cmds(i)(j), init = False)
        PE_j.io.clear := clear_cmds(i)(j) || ap_start
        PE_j.io.w_tile := w_tile_tree(i)
        array_computeDone(i)(j) := PE_j.io.computeDone
        array_accumulateDone(i)(j) := PE_j.io.accumulateDone

        if (i == 0) {
          PE_j.io.x_tile := x_tile
          PE_j.io.streamX := stream_X_column(j)
        } else {
          PE_j.io.x_tile := peArray(i - 1)(j).io.x_out
          PE_j.io.streamX := peArray(i - 1)(j).io.streamX_out
        }

        if (j == 0) {
          PE_j.io.accumTile.clearAll()
          PE_j.io.accumulate := startAccumulate(i)
        } else {
          PE_j.io.accumTile := peArray(i)(j - 1).io.outputTile
          PE_j.io.accumulate := peArray(i)(j - 1).io.accumulateDone
        }
        peArray(i)(j) = PE_j
      }
    }

  // Aggregate PE Array Outputs & Setup Readback
    val pipelined_accum_done = Vec(
      for (row <- 0 until NUM_PE) yield { RegNext(array_accumulateDone(row)(NUM_PE - 1), init = False) }
    )
    val all_pipelined_accum_done = pipelined_accum_done.asBits.andR

  // 1. Pipeline the select signal immediately to break the critical path
    val last_col_outputs = Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE)
    for (row <- 0 until NUM_PE) {
      last_col_outputs(row) := peArray(row)(NUM_PE - 1).io.outputTile.asBits
    }

  // 2. Register it to cross SLR boundaries cleanly
    val row_mux_regs = RegNext(last_col_outputs)
    val row_index_reg = RegNext(row_index) 

  // 3. Simple 8:1 MUX instead of a 64:1 massive crossbar
    val final_readback_bus = row_mux_regs(row_index_reg)

  // PP Buffer wiring
    ppBuf.io.readDone := False
    ppBuf.io.start := ap_start
    ppBuf.io.writeAddress := decodedInst.arg2.asUInt.resize(ppBuf.io.writeAddress.getWidth)
    ppBuf.io.writeAddressY := writeAddressY
    ppBuf.io.writeDataY := resultReg
    ppBuf.io.dataIn.valid := False
    ppBuf.io.dataIn.payload := loadReg.resized
    ppBuf.io.readAddressY := decodedInst.arg2.asUInt.resize(ppBuf.io.readAddressY.getWidth)
    ppBuf.io.writeEnableY1 := writeEnableY && !writeTarget
    ppBuf.io.writeEnableY2 := writeEnableY && writeTarget

    val dist_base_X = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init (0)
    val dist_base_W = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init (0)
    val start_dist_fsm = RegInit(False)
    val dist_fsm_busy = RegInit(False)
    val dist_force_read_addr = UInt(log2Up(conf.NUM_TILES) bits)

    // Pipeline registers to hold the multiplier outputs and col_val
    val mul_X_reg = Reg(UInt(32 bits)) init (0)
    val mul_W_reg = Reg(UInt(32 bits)) init (0)
    val mul_Y_reg = Reg(UInt(32 bits)) init (0)
    val saved_col_val = Reg(UInt(32 bits)) init (0)
    
    // Per-channel counters for LOAD_TILES instruction tracking
    val multi_channel_beats = Array.fill(NUM_CHANNELS)(Counter(Math.max(BEATS_X, BEATS_W) * conf.NUM_TILES + 1))
    dist_force_read_addr := 0
    start_dist_fsm := False

  // Distribute FSM
    val distFsm = new StateMachine {
      val IDLE = new State with EntryPoint
      val DIST_X_ADDR, DIST_X_SEND, DIST_W_ADDR, DIST_W_SEND, SYNC = new State
      val col_cnt = Counter(NUM_PE)
      val row_cnt = Counter(NUM_PE)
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

      DIST_X_ADDR.whenIsActive {
        dist_fsm_busy := True
        dist_force_read_addr := (dist_base_X + col_cnt.value).resized
        goto(DIST_X_SEND)
      }

      DIST_X_SEND.whenIsActive {
        dist_fsm_busy := True
        dist_force_read_addr := (dist_base_X + col_cnt.value).resized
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
        goto(DIST_W_SEND)
      }

      DIST_W_SEND.whenIsActive {
        dist_fsm_busy := True
        dist_force_read_addr := (dist_base_W + (row_cnt.value * U(NUM_PE)) + col_cnt.value).resized
        streamW_cmds(row_cnt.value)(col_cnt.value) := True
        col_cnt.increment()
        when(col_cnt.willOverflowIfInc) {
          row_cnt.increment()
          when(row_cnt.willOverflowIfInc) {
            row_cnt.clear()
            sync_cnt.clear()
            goto(SYNC)
          } otherwise {
            goto(DIST_W_ADDR)
          }
        } otherwise {
          goto(DIST_W_ADDR)
        }
      }

      SYNC.whenIsActive {
        dist_fsm_busy := True
        for (col <- 0 until NUM_PE) {
          enable_cmds(sync_cnt.value)(col) := True
        }
        sync_cnt.increment()
        when(sync_cnt.willOverflowIfInc) {
          ppBuf.io.readDone := True 
          goto(IDLE)
        }
      }
    }

  // MUX Read ports between Main FSM and the Distribute FSM
    ppBuf.io.readAddress := Mux(
      dist_fsm_busy,
      dist_force_read_addr,
      decodedInst.arg2.asUInt.resize(ppBuf.io.readAddress.getWidth)
    )

    ppBuf.io.dataType := decodedInst.arg5.asUInt.resize(ppBuf.io.dataType.getWidth)

  // Top FSM definition
    val fsm = new StateMachine {
      setEncoding(binaryOneHot)

      val IDLE = new State with EntryPoint
      val LOAD_INSTR, WAIT_READ_INSTR, WRITE_INSTR, LOAD, LOAD_TILES, CLEAR, STORE, FETCH, WAIT_FETCH, WAIT_FETCH_2, CALC_MUL, CALC_ADD, DECODE,
          EXEC_ASSIGN, EXEC_ADD, EXEC_LOOP, EXEC_COPY, WAIT_PE, WAIT_PE_ALL, READ_REQUEST, READ_CAPTURE,
          WAIT_READ_CAPTURE, NEXT, DONE, WAIT_ACCUM_ALL = new State

  // AXI Bus Default Assignments
      io.sq_rd.valid := False
      io.sq_rd.payload.clearAll()
      io.sq_wr.valid := False
      io.sq_wr.payload.clearAll()
      
      // Default Multi-channel states
      for(i <- 0 until NUM_CHANNELS) {
        io.axis_card_send(i).tdata := 0
        io.axis_card_send(i).tkeep := 0
        io.axis_card_send(i).tid := 0
        io.axis_card_send(i).tlast := False
        io.axis_card_send(i).tvalid := False
        io.axis_card_recv(i).tready := False
        
        // Assume ppBuf has been updated to accept a Vec for W multi-bank loading
        ppBuf.io.dataInW(i).valid := False
        ppBuf.io.dataInW(i).payload := io.axis_card_recv(i).tdata
      }

      io.cq_rd.ready := True
      io.cq_wr.ready := True

      IDLE.whenIsActive {
        when(ap_start) { goto(LOAD_INSTR) }
      }

      LOAD_INSTR.onEntry { instrCmdSent := False }

      LOAD_INSTR.whenIsActive {
        when(cnt_instr_beats.value < CURRENT_INSTR_BEATS) {
          val instrAddr = hbmInstrAddress + (cnt_instr_beats.value * (conf.BUS_WIDTH / 8))
          io.sq_rd.valid := !instrCmdSent
          io.sq_rd.last := True
          io.sq_rd.payload.vaddr := instrAddr
          io.sq_rd.payload.len := conf.BUS_WIDTH / 8
          io.sq_rd.payload.pid := 0
          when(io.sq_rd.fire) { instrCmdSent := True }

          // Use Channel 0 for Instruction Fetch
          io.axis_card_recv(0).tready := True
          when(io.axis_card_recv(0).tvalid) {
            axiReadData := io.axis_card_recv(0).tdata(conf.BUS_WIDTH - 1 downto 0)
            writeIdx.clear()
            goto(WAIT_READ_INSTR)
          }
        } otherwise { goto(FETCH) }
      }

      WAIT_READ_INSTR.whenIsActive { goto(WRITE_INSTR) }

      WRITE_INSTR.whenIsActive {
        when(instWriteAddr < conf.INST_COUNT) {
          instWriteEnable := True
          instWriteAddr := instWriteAddr + 1
        }
        when(writeIdx.willOverflowIfInc) {
          cnt_instr_beats.increment()
          goto(LOAD_INSTR)
        }
        writeIdx.increment()
      }

      FETCH.whenIsActive { goto(WAIT_FETCH) }
      WAIT_FETCH.whenIsActive { goto(WAIT_FETCH_2) }
      WAIT_FETCH_2.whenIsActive { goto(CALC_MUL) }

      // PIPELINE STAGE 1: Variable Read & Multiply
      CALC_MUL.whenIsActive {
        val row_val = varBank(decodedInst.arg3.asUInt.resize(log2Up(NUM_VARS)))
        val col_val = varBank(decodedInst.arg4.asUInt.resize(log2Up(NUM_VARS)))
        saved_col_val := col_val 

        val tiles_per_row_X = (reg_K >> log2Up(K_TILE)).resize(32)
        val tiles_per_row_W = (reg_N >> log2Up(N_TILE)).resize(32)
        val tiles_per_row_Y = (reg_N >> log2Up(N_TILE)).resize(32)

        mul_X_reg := ((row_val * tiles_per_row_X)).resized
        mul_W_reg := ((row_val * tiles_per_row_W)).resized
        mul_Y_reg := ((row_val * tiles_per_row_Y)).resized

        goto(CALC_ADD)
      }

      // PIPELINE STAGE 2: Addition
      CALC_ADD.whenIsActive {
        tile_idx_X_reg := mul_X_reg + saved_col_val
        tile_idx_W_reg := mul_W_reg + saved_col_val
        tile_idx_Y_reg := mul_Y_reg + saved_col_val

        goto(DECODE)
      }

      DECODE.whenIsActive {
        active_read_base_addr := Mux(
          isX,
          hbmBaseAddressX_reg + (tile_idx_X_reg * U(TILE_BYTES_X)).resize(48),
          hbmBaseAddressW_reg + (tile_idx_W_reg * U(TILE_BYTES_W)).resize(48)
        )

        active_write_base_addr := hbmBaseAddressY_reg + (tile_idx_Y_reg * U(TILE_BYTES_Y)).resize(48)

        switch(decodedInst.opcode) {
          is(0) { goto(NEXT) }
          is(opcodes.ASSIGN) { goto(EXEC_ASSIGN) }
          is(opcodes.ADD) { goto(EXEC_ADD) }
          is(opcodes.LOOP) { goto(EXEC_LOOP) }
          is(opcodes.LOAD_PP) { goto(LOAD) }
          is(opcodes.LOAD_TILES) { goto(LOAD_TILES) } 
          is(opcodes.STORE_PP) { goto(STORE) }
          is(opcodes.GET_FROM_PE) { goto(READ_REQUEST) }
          is(opcodes.WAIT_FINISHED_ALL) { goto(WAIT_PE_ALL) }
          is(opcodes.WAIT_ACC_ALL) { goto(WAIT_ACCUM_ALL) }
          is(opcodes.CLEAR_PE) { goto(CLEAR) }
          is(opcodes.END) { goto(DONE) }
          is(opcodes.COPY) { goto(EXEC_COPY) }
          is(opcodes.DISTRIBUTE_AND_SYNC_ALL) { 
            dist_base_X := decodedInst.arg1.asUInt.resized
            dist_base_W := decodedInst.arg2.asUInt.resized
            start_dist_fsm := True
            goto(NEXT)
          }
          is(opcodes.SEND_TO_ACC_ALL) { 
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

      EXEC_COPY.whenIsActive {
        varBank(decodedInst.arg1.asUInt.resize(log2Up(NUM_VARS))) := varBank(
          decodedInst.arg2.asUInt.resize(log2Up(NUM_VARS))
        )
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

      // ==========================================
      // STANDARD SINGLE-CHANNEL LOAD (USED FOR X)
      // ==========================================
      LOAD.onEntry {
        aw_fired := False
        cnt_load_beats.clear()
      }

      LOAD.whenIsActive {
        val fetchBytes = Mux(isX, U(TILE_BYTES_X, 32 bits), U(TILE_BYTES_W, 32 bits))
        val fetchBeats = Mux(isX, U(BEATS_X, 32 bits), U(BEATS_W, 32 bits))

        io.sq_rd.valid := !aw_fired
        io.sq_rd.last := True
        io.sq_rd.payload.vaddr := active_read_base_addr
        io.sq_rd.payload.len := fetchBytes.resized
        io.sq_rd.payload.pid := 0

        when(io.sq_rd.fire) { aw_fired := True }

        // Standard Load uses Channel 0
        io.axis_card_recv(0).tready := True
        ppBuf.io.dataIn.valid := False

        when(io.axis_card_recv(0).tvalid && io.axis_card_recv(0).tready) {
          val loadChunks = loadReg.subdivideIn(conf.BUS_WIDTH bits)
          val safe_idx = Mux(cnt_load_beats.value >= fetchBeats, U(0), cnt_load_beats.value).resized
          loadChunks(safe_idx) := io.axis_card_recv(0).tdata
          cnt_load_beats.increment()
        }

        when(cnt_load_beats.value === fetchBeats) {
          io.axis_card_recv(0).tready := False
          ppBuf.io.dataIn.valid := True
          when(ppBuf.io.dataIn.ready) {
            goto(NEXT)
          }
        }
      }

      // ==========================================
      // NEW PARALLEL MULTI-CHANNEL LOAD (W TILES)
      // ==========================================
      LOAD_TILES.onEntry {
        aw_fired := False
        multi_channel_beats.foreach(_.clear())
      }

      LOAD_TILES.whenIsActive {
        // arg3 holds the total number of tiles requested
        
        io.sq_rd.valid := !aw_fired
        io.sq_rd.last := True
        io.sq_rd.payload.vaddr := active_read_base_addr
        io.sq_rd.payload.len := total_bytes
        io.sq_rd.payload.pid := 0
        
        when(io.sq_rd.fire) { aw_fired := True }
        
        // Coyote stripes the DMA request across all 8 channels automatically
        // Calculate the individual beat threshold per channel
        val total_beats = total_tiles * U(BEATS_W)
        val beats_per_channel = (total_beats >> log2Up(NUM_CHANNELS)).resized
        
        for(i <- 0 until NUM_CHANNELS) {
          // Assume ppBuf has been expanded to accept Vec of inputs for W bank
          // Example: io.axis_card_recv(i).tready := ppBuf.io.dataInW(i).ready
          io.axis_card_recv(i).tready := True
          
          when(io.axis_card_recv(i).tvalid && io.axis_card_recv(i).tready) {
            multi_channel_beats(i).increment()
            // In your actual design, map tdata directly into your Banked BRAM here
            ppBuf.io.dataInW(i).payload := io.axis_card_recv(i).tdata
            ppBuf.io.dataInW(i).valid := True
          }
        }
        
        // Check if all channels have reached their target beat count
      val all_channels_done = multi_channel_beats.map(_.value === beats_per_channel).reduce(_ && _)        
        when(aw_fired && all_channels_done) {
            goto(NEXT)
        }
      }

      STORE.onEntry {
        aw_fired := False
        w_fired := False
        cq_fired := False
        cnt_store_beats.clear()
      }

      STORE.whenIsActive {
        io.sq_wr.valid := !aw_fired
        io.sq_wr.last := True
        io.sq_wr.payload.vaddr := active_write_base_addr
        io.sq_wr.payload.len := U(TILE_BYTES_Y, 32 bits).resized
        io.sq_wr.payload.pid := 0

        when(io.sq_wr.fire) { aw_fired := True }
        when(io.cq_wr.valid) { cq_fired := True }

        val totalBeats = U(BEATS_Y, 32 bits)
        val isLastBeat = (cnt_store_beats.value === (totalBeats - 1))

        // Store exclusively uses Channel 0
        io.axis_card_send(0).tvalid := aw_fired && !w_fired
        io.axis_card_send(0).tlast := isLastBeat
        io.axis_card_send(0).tid := 0
        io.axis_card_send(0).tkeep.setAll()

        val storeChunks = resultReg.subdivideIn(conf.BUS_WIDTH bits)
        val safe_idx = Mux(w_fired, U(0), cnt_store_beats.value).resized
        io.axis_card_send(0).tdata := storeChunks(safe_idx)

        when(io.axis_card_send(0).tready && io.axis_card_send(0).tvalid) {
          cnt_store_beats.increment()
          when(isLastBeat) {
            w_fired := True
          }
        }

        when(w_fired && cq_fired) {
          goto(NEXT)
        }
      }

      WAIT_PE_ALL.whenIsActive {
        when(!dist_fsm_busy && all_array_computeDone) {
          goto(NEXT)
        }
      }

      WAIT_ACCUM_ALL.whenIsActive {
        when(!dist_fsm_busy && all_pipelined_accum_done) {
          goto(NEXT)
        }
      }

      READ_REQUEST.whenIsActive { goto(WAIT_READ_CAPTURE) }
      WAIT_READ_CAPTURE.whenIsActive { goto(READ_CAPTURE) }
      READ_CAPTURE.whenIsActive { resultReg := final_readback_bus; goto(NEXT) }

      DONE.whenIsActive {
        pc.clear()
        cnt_instr_beats.clear()
        writeIdx.clear()
        instWriteAddr := 0
        goto(IDLE)
      }
    }

    ap_done := fsm.isActive(fsm.DONE)
    ap_idle := fsm.isActive(fsm.IDLE)
  }