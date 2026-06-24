package gemmacc.src
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._
import gemmacc.SystemConfig


class PE(isAccumulator: Boolean = false, inputWidthX: Int = 8, inputWidthW: Int=8, accumWidth: Int = 32, conf: SystemConfig) extends Component {
  
  val K_TILE = conf.K_TILE
  val M_TILE = conf.M_TILE
  val N_TILE = conf.N_TILE

  val io = new Bundle {
    val x_tile = in Vec(Vec(UInt(conf.XdataBits bits), K_TILE), M_TILE)
    val x_out = out Vec(Vec(UInt(conf.XdataBits bits), K_TILE), M_TILE)
    val streamX_out = out Bool()
    val w_tile = in Vec(Vec(UInt(conf.WdataBits bits), N_TILE), K_TILE)
    val enable = in Bool()
    val clear  = in Bool()
    val streamX = in Bool()
    val streamW = in Bool()
    val readDone = out Bool()
    val computeDone = out Bool()
    val accumTile = in Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)
    val accumulate = in Bool()
    val accumulateDone = out Bool()
    val outputTile = out Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)
  }

  val computedTile = Reg(Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)) 
  
  val x_tile_reg = Reg(Vec(Vec(UInt(conf.XdataBits bits), K_TILE), M_TILE)) 
  val w_tile_reg = Reg(Vec(Vec(UInt(conf.WdataBits bits), N_TILE), K_TILE))
  
  val computeDone = RegInit(False)
  val accumulateDone = RegInit(False)
  
  io.computeDone := computeDone
  io.accumulateDone := accumulateDone
  io.readDone := False
  io.x_out := x_tile_reg

  val outTileReg = Reg(Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE))
  io.outputTile := outTileReg
  
  io.streamX_out := RegNext(io.streamX, init = False)

  // Data Loading 
  when(io.streamX){
    x_tile_reg := io.x_tile
    io.readDone := True
    computeDone := False
    accumulateDone := False
  }

  when(io.streamW){
    w_tile_reg := io.w_tile
    io.readDone := True
    computeDone := False
    accumulateDone := False
  }

  //External Accumulation 
  when(io.accumulate){
    for(m <- 0 until M_TILE) {
      for(n <- 0 until N_TILE) {
        outTileReg(m)(n) := computedTile(m)(n) + io.accumTile(m)(n)
      }
    }
    accumulateDone := True
  }

  val k_cnt = Counter(K_TILE)
  val isComputing = RegInit(False)

  when(io.clear) {
    computeDone := False
    accumulateDone := False
    isComputing := False
    k_cnt.clear()
    computedTile.foreach(_.foreach(_ := U(0, conf.YdataBits bits)))
    
  } elsewhen(io.enable) {
    accumulateDone := False
    computeDone := False
    isComputing := True   
    k_cnt.clear()
  }

  // k_cnt controls the pipeline feed
  when(isComputing) {
    k_cnt.increment()
    when(k_cnt.willOverflowIfInc) {
      isComputing := False
    }
  }

  val x_selected = Vec(UInt(conf.XdataBits bits), M_TILE)
  val w_selected = Vec(UInt(conf.WdataBits bits), N_TILE)

  for(m <- 0 until M_TILE) {
    // Default to 0 when not computing to prevent unknown X states in simulation
    x_selected(m) := RegNext(Mux(isComputing, x_tile_reg(m)(k_cnt.value), U(0)))
  }
  for(n <- 0 until N_TILE) {
    w_selected(n) := RegNext(Mux(isComputing, w_tile_reg(k_cnt.value)(n), U(0)))
  }


  // We must delay the loop boundaries by 2 cycles to match the data pipeline
  val math_valid_stage1 = RegNext(isComputing, init = False)
  val math_valid_stage2 = RegNext(math_valid_stage1, init = False)

  val is_first_k_stage1 = RegNext(isComputing && k_cnt.value === U(0), init = False)
  val is_first_k_stage2 = RegNext(is_first_k_stage1, init = False)

  val is_last_k_stage1 = RegNext(isComputing && k_cnt.willOverflowIfInc, init = False)
  val is_last_k_stage2 = RegNext(is_last_k_stage1, init = False)

  when(is_last_k_stage2) {
    computeDone := True
  }


  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
      
      val product = RegNext(x_selected(m) * w_selected(n))
      product.addAttribute("use_dsp", "yes")

      when(math_valid_stage2) {
        if(isAccumulator) {
          computedTile(m)(n) := computedTile(m)(n) + product.resized
        } else {
          when(is_first_k_stage2) {
            computedTile(m)(n) := product.resized
          } otherwise {
            computedTile(m)(n) := computedTile(m)(n) + product.resized
          }
        }
      }
    }
  }
}