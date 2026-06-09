package gemacc.src.sim.seq
import gemacc.src.sim.seq.Params
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._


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

  // execute over K_TILE clock cycles
  when(isComputing) {
    for(m <- 0 until M_TILE) {
      for(n <- 0 until N_TILE) {
        val product = x_tile_reg(m)(k_cnt.value) * w_tile_reg(k_cnt.value)(n)

        product.addAttribute("use_dsp", "yes")

        if(isAccumulator) {
          computedTile(m)(n) := computedTile(m)(n) + product.resized
        } else {
          when(k_cnt.value === U(0)) {
            computedTile(m)(n) := product.resized
          } otherwise {
            computedTile(m)(n) := computedTile(m)(n) + product.resized
          }
        }
      }
    }

    k_cnt.increment()
    
    when(k_cnt.willOverflowIfInc) {
      isComputing := False
      computeDone := True
    }
  }
}