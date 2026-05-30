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
    val x_tile = in Vec(Vec(UInt(8 bits), M_TILE), K_TILE)
    val w_tile = in Vec(Vec(UInt(8 bits), K_TILE), N_TILE)
    val enable = in Bool()
    val clear  = in Bool()
    val streamX = in Bool()
    val streamW = in Bool()
    val readDone = out Bool()
    val computeDone = out Bool()
    val accumTile = in Vec(Vec(UInt(32 bits), N_TILE), M_TILE)
    val accumulate = in Bool()
    val accumulateDone = out Bool()
    // Data Output 
    //val outSum = out UInt(accumWidth bits)
    val outputTile = out Vec(Vec(UInt(32 bits), N_TILE), M_TILE)
    
  }

  val computedTile =  Reg(Vec(Vec(UInt(32 bits), N_TILE), M_TILE)) // should add clear signal to clear all the PEs when new matrix mult is loaded
  
  val accumTile = Reg(Vec(Vec(UInt(32 bits), N_TILE), M_TILE)) 
  accumTile := io.accumTile
  io.outputTile := computedTile

  val x_tile = Reg(Vec(Vec(UInt(8 bits), M_TILE), K_TILE)) 
  val w_tile = Reg(Vec(Vec(UInt(8 bits), K_TILE), N_TILE)) 
  val computeDone = RegInit(False)
  val accumulateDone = RegInit(False)
  io.computeDone := computeDone
  io.accumulateDone := accumulateDone
  io.readDone := False

  when(io.streamX){
    x_tile := io.x_tile
    io.readDone := True
    computeDone := False
    accumulateDone := False
  }

   when(io.streamW){
    w_tile := io.w_tile
    io.readDone := False
    computeDone := False
    accumulateDone := False
  }

  when(io.accumulate){
    for(m <- 0 until M_TILE) {
      for(n <- 0 until N_TILE) {
        computedTile(m)(n) := computedTile(m)(n) + accumTile(n)(m)
      }
    }
    accumulateDone := True
  }

  //val accumulator = Reg(UInt(accumWidth bits)) init(0)
  //val multResult = x * w
  
  when(io.clear) {
    computeDone := False
    accumulateDone := False
    computedTile.foreach(_.foreach(_ := U(0, 32 bits)))

    //accumulator := 0
  } elsewhen(io.enable) {
  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
        val k_multiplications = for(k <- 0 until K_TILE) yield {
        x_tile(m)(k) * w_tile(k)(n)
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
