package gemmacc.src

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import gemmacc.coyote.ReqT

trait ISAController { this: GlobalController => 
    lazy val initISAController = new Area {        // Top FSM definition
        val fsm = new StateMachine {
            setEncoding(binaryOneHot)

            val IDLE = new State with EntryPoint
            val LOAD_INSTR, WAIT_READ_INSTR, WRITE_INSTR, LOAD, LOAD_TILES, CLEAR, STORE, FETCH, WAIT_FETCH, WAIT_FETCH_2, CALC_MUL, CALC_ADD, DECODE,
                EXEC_ASSIGN, EXEC_ADD, EXEC_LOOP, EXEC_COPY, WAIT_PE, WAIT_PE_ALL, READ_REQUEST, READ_CAPTURE,
                WAIT_READ_CAPTURE, NEXT, DONE, WAIT_ACCUM_ALL = new State

                /*   val IDLE   = new State with EntryPoint
    val LOAD_INSTR, WAIT_READ_INSTR, WRITE_INSTR, LOAD, CLEAR, STORE, FETCH, WAIT_FETCH, DECODE, EXEC_ASSIGN, EXEC_ADD, EXEC_LOOP,
        EXEC_COPY, DISTRIBUTE, WAIT_DISTRIBUTE, SYNC_PE, SYNC_PE_ROW, WAIT_PE,WAIT_PE_ALL, START_ACCUM, WAIT_ACCUM, READ_REQUEST, READ_CAPTURE, NEXT, DONE, DISTRIBUTE_ALL_SYNC, DISTRIBUTE_ALL, WAIT_ACCUM_ALL= new State
   
 */

            // Helper function to init Coyote DMA Request 
            def initReq(req: ReqT, opcode: UInt): Unit = {
            req.opcode := opcode 
            req.strm   := 0  // STRM_CARD
            req.mode   := False
            req.rdma   := False
            req.remote := False
            req.vfid   := 0
            req.pid    := 0
            req.dest   := 0
            req.last   := True
            req.vaddr  := 0
            req.len    := 0
            req.actv   := False
            req.host   := False
            req.offs   := 0
            req.rsrvd  := 0
            }

            io.sq_rd.valid := False
            initReq(io.sq_rd.payload, 1) // LOCAL_READ
            
            io.sq_wr.valid := False
            initReq(io.sq_wr.payload, 2) // LOCAL_WRITE
            
            // Default Multi-channel states
            for(i <- 0 until NUM_CHANNELS) {
            io.axis_card_send(i).tdata := 0
            io.axis_card_send(i).tkeep := 0
            io.axis_card_send(i).tid := 0
            io.axis_card_send(i).tlast := False
            io.axis_card_send(i).tvalid := False
            io.axis_card_recv(i).tready := False
            
            ppBuf.io.dataInW(i).valid := False
            ppBuf.io.dataInW(i).payload := io.axis_card_recv(i).tdata
            }

            // Accept CQ ACKs 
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
                io.sq_rd.payload.vaddr := instrAddr
                io.sq_rd.payload.len := conf.BUS_WIDTH / 8
                io.sq_rd.payload.dest := 0 // Port 0
                when(io.sq_rd.fire) { instrCmdSent := True }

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
                start_PE_fsm := True
                goto(NEXT)
                }
                is(opcodes.SEND_TO_ACC_ALL) { 
                send_to_acc_cmd := True
                goto(NEXT)
                }
                /*         is(opcodes.SEND_TO_PE)     { pe_send_mode := conf.PE_SINGLE; goto(DISTRIBUTE) }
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
 */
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

            CLEAR.whenIsActive { clear_pe_cmd := True; goto(NEXT) }

            LOAD.onEntry {
            aw_fired := False
            cnt_load_beats.clear()
            }

            LOAD.whenIsActive {
            val fetchBytes = Mux(isX, U(TILE_BYTES_X, 32 bits), U(TILE_BYTES_W, 32 bits))
            val fetchBeats = Mux(isX, U(BEATS_X, 32 bits), U(BEATS_W, 32 bits))

            io.sq_rd.valid := !aw_fired
            io.sq_rd.payload.vaddr := active_read_base_addr
            io.sq_rd.payload.len := fetchBytes.resized
            io.sq_rd.payload.dest := 0 

            when(io.sq_rd.fire) { aw_fired := True }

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

            LOAD_TILES.onEntry {
            aw_fired := False
            req_cnt.clear()
            multi_channel_beats.foreach(_.clear())
            channel_beat_cnt.foreach(_.clear()) 
            }

            LOAD_TILES.whenIsActive {
            val total_tiles = decodedInst.arg1.asUInt.resize(32)
            val total_bytes = (total_tiles * U(TILE_BYTES_W)).resized
            
            val bytes_per_channel = (total_bytes >> log2Up(NUM_CHANNELS)).resized
            val beats_per_channel = (bytes_per_channel >> log2Up(conf.BUS_WIDTH / 8)).resized
            
            io.sq_rd.valid := !aw_fired
            io.sq_rd.payload.vaddr := active_read_base_addr + (req_cnt.value * bytes_per_channel).resized
            io.sq_rd.payload.len := bytes_per_channel
            io.sq_rd.payload.dest := req_cnt.value.resized
            
            when(io.sq_rd.fire) {
                req_cnt.increment()
                when(req_cnt.willOverflowIfInc) {
                aw_fired := True
                }
            }
            
            for(i <- 0 until NUM_CHANNELS) {
                io.axis_card_recv(i).tready := ppBuf.io.dataInW(i).ready
                val fire = io.axis_card_recv(i).tvalid && io.axis_card_recv(i).tready
                
                val loadChunks = loadRegW(i).subdivideIn(conf.BUS_WIDTH bits)
                when(fire) {
                loadChunks(channel_beat_cnt(i).value) := io.axis_card_recv(i).tdata
                channel_beat_cnt(i).increment()
                multi_channel_beats(i).increment()
                }
                
                val assembledTile = Bits(conf.W_TILE_SIZE bits)
                assembledTile := loadRegW(i)
                val assembledChunks = assembledTile.subdivideIn(conf.BUS_WIDTH bits)
                when(fire) {
                assembledChunks(channel_beat_cnt(i).value) := io.axis_card_recv(i).tdata
                }
                
                ppBuf.io.dataInW(i).payload := assembledTile
                ppBuf.io.dataInW(i).valid := fire && channel_beat_cnt(i).willOverflowIfInc
            }
            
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
            io.sq_wr.payload.vaddr := active_write_base_addr
            io.sq_wr.payload.len := U(TILE_BYTES_Y, 32 bits).resized
            io.sq_wr.payload.dest := 0 

            when(io.sq_wr.fire) { aw_fired := True }
            when(io.cq_wr.valid) { cq_fired := True }

            val totalBeats = U(BEATS_Y, 32 bits)
            val isLastBeat = (cnt_store_beats.value === (totalBeats - 1))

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
            when(!PE_fsm_busy && all_array_computeDone) {
                goto(NEXT)
            }
            }

            WAIT_ACCUM_ALL.whenIsActive {
            when(!PE_fsm_busy && all_pipelined_accum_done) {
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
            // currently unused, can be uncommented to use fine grained instructions again
            /* 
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
 */
        }


        ap_done := fsm.isActive(fsm.DONE)
        ap_idle := fsm.isActive(fsm.IDLE)
    }.setName("isa_controller") // for fst wave debug
    
}