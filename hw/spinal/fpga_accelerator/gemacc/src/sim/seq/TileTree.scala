package gemacc.src.sim.seq
import gemacc.src.sim.seq.Params

import spinal.core._
import spinal.lib._

class TileTree(NUM_PE: Int, M_TILE: Int, N_TILE: Int) extends Component {

  val io = new Bundle {
    val tileOutputs = in Vec(Vec(Vec(UInt(32 bits), N_TILE), M_TILE), NUM_PE)
    val startAccumulate = in Bool()
    val clear = in Bool()
    // have a signal for when accumulation is finished 
    val accumulateDone = out Bool()
    val finalSumTile = out Vec(Vec(UInt(32 bits), N_TILE), M_TILE)
  }
  // accumulate all the tiles 
  //val finalSumTile = Reg(Vec(Vec(UInt(32 bits), N_TILE), M_TILE))
  val accumTile = Reg(Vec(Vec(UInt(32 bits), N_TILE), M_TILE))
  //val k_counter = Counter(0 until K_TILE)
  // Loop through every single value in the tile
  // have some signal trigger like a valid 
  io.accumulateDone := False
  //io.clear := False
  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
      accumTile(m)(n).init(0)
    }
  }
  when(io.clear) {
  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
      accumTile(m)(n):=0
    }
  }
  }

  when(io.startAccumulate){
  for(m <- 0 until M_TILE) {
    for(n <- 0 until N_TILE) {
      
      val valAccum = Vec(io.tileOutputs.map(tile => tile(m)(n)))
      
      accumTile(m)(n) := (accumTile(m)(n) + valAccum.reduceBalancedTree(_ + _)).resized
      
    }
    }
    io.accumulateDone := True
  }
  io.finalSumTile := accumTile
}