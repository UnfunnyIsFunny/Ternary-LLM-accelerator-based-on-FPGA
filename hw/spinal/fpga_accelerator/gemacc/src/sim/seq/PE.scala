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
    // Data Output 
    //val outSum = out UInt(accumWidth bits)
    val outputTile = out Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)
    
  }

  val computedTile =  Reg(Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)) // should add clear signal to clear all the PEs when new matrix mult is loaded
  
  //val accumTile = Reg(Vec(Vec(UInt(conf.YdataBits bits), N_TILE), M_TILE)) 
  //accumTile := io.accumTile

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

  
  when(io.streamX){
    x_tile_reg := io.x_tile  // or io.x_col if you updated to 1D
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

  when(io.accumulate){
    for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
      outTileReg(m)(n) := computedTile(m)(n) + io.accumTile(m)(n)
    }
  }
    accumulateDone := True
  }

  //val accumulator = Reg(UInt(accumWidth bits)) init(0)
  //val multResult = x * w
  
  when(io.clear) {
    computeDone := False
    accumulateDone := False
    computedTile.foreach(_.foreach(_ := U(0, conf.YdataBits bits)))

    //accumulator := 0
  } elsewhen(io.enable) {
    accumulateDone := False
  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
        val k_multiplications = for(k <- 0 until K_TILE) yield {
        x_tile_reg(m)(k) * w_tile_reg(k)(n)
      }
      if(isAccumulator){
        computedTile(m)(n) := computedTile(m)(n) + (k_multiplications.reduceBalancedTree(_ + _)).resized
      } else {
      computedTile(m)(n) := (k_multiplications.reduceBalancedTree(_ + _)).resized
      }
    }
  }
  computeDone := True

}
  /* when(beatCounter.willOverflowIfInc) { // If we just hit 64 beats (4 KB)
          writeAddress := 0
          goto(LOAD_W)
        } */

  //io.outSum := accumulator

}
