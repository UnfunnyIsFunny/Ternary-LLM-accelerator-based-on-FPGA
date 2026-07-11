package gemmacc.src

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import gemmacc.SystemConfig
import gemmacc.{TileInputType, TileOperationType}

class PEArrayController(conf: SystemConfig) extends Component {
  val NUM_PE = conf.NUM_PE
  val M_TILE = conf.M_TILE
  val K_TILE = conf.K_TILE
  val N_TILE = conf.N_TILE

  val io = new Bundle {
    val ap_start = in Bool()
    val clear_all = in Bool()
    val start_accumulate_all = in Bool()
    val start_PE_fsm = in Bool()
    
    val x_tile = in Vec(Vec(UInt(conf.XdataBits bits), K_TILE), M_TILE)
    val w_tile = in Vec(Vec(UInt(conf.WdataBits bits), N_TILE), K_TILE)
    val row_index = in UInt(log2Up(NUM_PE) bits)
    val dist_base_X = in UInt(log2Up(conf.NUM_TILES) bits)
    val dist_base_W = in UInt(log2Up(conf.NUM_TILES) bits)

    val all_array_computeDone = out Bool()
    val all_pipelined_accum_done = out Bool()
    val PE_fsm_busy = out Bool()
    val dist_force_read_addr = out UInt(log2Up(conf.NUM_TILES) bits)
    val final_readback_bus = out Bits(conf.Y_TILE_SIZE bits)
    val trigger_readDone = out Bool()
    val default_read_addr = in UInt(log2Up(conf.NUM_TILES) bits)
  
    val final_ppbuf_read_addr = out UInt(log2Up(conf.NUM_TILES) bits)
  }

  val w_tile_tree = Vec(for (row <- 0 until NUM_PE) yield RegNext(io.w_tile))
  val peArray = Array.ofDim[PE](NUM_PE, NUM_PE)
  
  val startAccumulate = Vec(Bool(), NUM_PE)
  val stream_X_column = Vec(Bool(), NUM_PE)
  val streamW_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val clear_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val enable_cmds = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_computeDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)
  val array_accumulateDone = Vec(Vec(Bool(), NUM_PE), NUM_PE)

  io.all_array_computeDone := array_computeDone.asBits.andR

  startAccumulate.foreach(_ := io.start_accumulate_all)
  stream_X_column.foreach(_ := False)
  streamW_cmds.foreach(_.foreach(_ := False))
  clear_cmds.foreach(_.foreach(_ := io.clear_all))
  enable_cmds.foreach(_.foreach(_ := False))
  

  val PE_fsm_busy = RegInit(False) 
  io.PE_fsm_busy := PE_fsm_busy
  
  val dist_force_read_addr = UInt(log2Up(conf.NUM_TILES) bits)
  dist_force_read_addr := 0
  io.dist_force_read_addr := dist_force_read_addr
  
  io.final_ppbuf_read_addr := Mux(
    PE_fsm_busy,
    dist_force_read_addr, 
    io.default_read_addr
  )
  
  for (i <- 0 until NUM_PE) {
    peArray(i) = new Array[PE](NUM_PE)

    for (j <- 0 until NUM_PE) {
      val PE_j = new PE(
        isAccumulator = true,
        inputWidthX = conf.XdataBits,
        inputWidthW = conf.WdataBits,
        accumWidth = conf.YdataBits,
        conf = conf
      )

      val do_clear = clear_cmds(i)(j) || io.ap_start
      val do_accum = if (j == 0) startAccumulate(i) else peArray(i)(j - 1).io.accumulateDone

      when(do_clear) {
        PE_j.io.operation := TileOperationType.CLEAR
        PE_j.io.enable := True
      } elsewhen (enable_cmds(i)(j)) {
        PE_j.io.operation := TileOperationType.MUL
        PE_j.io.enable := True
      } elsewhen (do_accum) {
        PE_j.io.operation := TileOperationType.ACC
        PE_j.io.enable := True
      } otherwise {
        PE_j.io.operation := TileOperationType.MUL 
        PE_j.io.enable := False
      }

      val load_w = RegNext(streamW_cmds(i)(j), init = False) 
      val load_x = if (i == 0) stream_X_column(j) else peArray(i - 1)(j).io.streamX_out

      when(load_w) {
        PE_j.io.inputType := TileInputType.W.asBits
        PE_j.io.loadStart := True
      } elsewhen (load_x) {
        PE_j.io.inputType := TileInputType.X.asBits
        PE_j.io.loadStart := True
      } otherwise {
        PE_j.io.inputType := 0 
        PE_j.io.loadStart := False
      }
      PE_j.io.loadEnd := False

      val x_data_in = if (i == 0) io.x_tile.asBits else peArray(i - 1)(j).io.x_out.asBits
      val w_data_in = w_tile_tree(i).asBits
      val acc_data_in = if (j == 0) U(0, conf.Y_TILE_SIZE bits).asBits else peArray(i)(j - 1).io.outputData.payload

      PE_j.io.inputData.valid := PE_j.io.loadStart || do_accum

      when(load_w) {
        PE_j.io.inputData.payload := w_data_in.resized
      } elsewhen(load_x) {
        PE_j.io.inputData.payload := x_data_in.resized
      } otherwise {
        PE_j.io.inputData.payload := acc_data_in.resized
      }

      array_computeDone(i)(j) := PE_j.io.computeDone
      array_accumulateDone(i)(j) := PE_j.io.accumulateDone

      peArray(i)(j) = PE_j
    }
  }

  val pipelined_accum_done = Vec(
    for (row <- 0 until NUM_PE) yield { RegNext(array_accumulateDone(row)(NUM_PE - 1), init = False) }
  )
  io.all_pipelined_accum_done := pipelined_accum_done.asBits.andR

  val last_col_outputs = Vec(Bits(conf.Y_TILE_SIZE bits), NUM_PE)
  for (row <- 0 until NUM_PE) {
    last_col_outputs(row) := peArray(row)(NUM_PE - 1).io.outputData.payload
  }

  val row_mux_regs = RegNext(last_col_outputs)
  val row_index_reg = RegNext(io.row_index) 
  io.final_readback_bus := row_mux_regs(row_index_reg)

  io.trigger_readDone := False

  val latched_dist_base_X = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init(0)
  val latched_dist_base_W = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init(0)

  val peFSM = new StateMachine {
    val IDLE = new State with EntryPoint
    val DIST_X_ADDR, DIST_X_SEND, DIST_W_ADDR, DIST_W_SEND, SYNC = new State
    val col_cnt = Counter(NUM_PE)
    val row_cnt = Counter(NUM_PE)
    val sync_cnt = Counter(NUM_PE)

    IDLE.whenIsActive {
      PE_fsm_busy := False
      when(io.start_PE_fsm) {
        PE_fsm_busy := True

        latched_dist_base_X := io.dist_base_X
        latched_dist_base_W := io.dist_base_W
        col_cnt.clear()
        row_cnt.clear()
        goto(DIST_X_ADDR)
      }
    }

    DIST_X_ADDR.whenIsActive {
      PE_fsm_busy := True
      dist_force_read_addr := (latched_dist_base_X + col_cnt.value).resized // NO io. prefix!
      goto(DIST_X_SEND)
    }

    DIST_X_SEND.whenIsActive {
      PE_fsm_busy := True
      dist_force_read_addr := (latched_dist_base_X + col_cnt.value).resized // NO io. prefix!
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
      PE_fsm_busy := True
      dist_force_read_addr := (latched_dist_base_W + (row_cnt.value * U(NUM_PE)) + col_cnt.value).resized
      goto(DIST_W_SEND)
    }

    DIST_W_SEND.whenIsActive {
      PE_fsm_busy := True
      dist_force_read_addr := (latched_dist_base_W + (row_cnt.value * U(NUM_PE)) + col_cnt.value).resized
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
      PE_fsm_busy := True
      for (col <- 0 until NUM_PE) {
        enable_cmds(sync_cnt.value)(col) := True
      }
      sync_cnt.increment()
      when(sync_cnt.willOverflowIfInc) {
        io.trigger_readDone := True 
        goto(IDLE)
      }
    }
  }
}