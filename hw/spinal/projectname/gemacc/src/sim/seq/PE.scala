package gemacc.src.sim.seq
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._


class PE(inputWidth: Int = 8, accumWidth: Int = 32) extends Component {
  
  val io = new Bundle {
    val x = in UInt(inputWidth bits)
    val w = in UInt(inputWidth bits)
    val enable = in Bool()
    val clear  = in Bool()
    val stream = in Bool()
    val readDone = out Bool()
    // Data Output 
    val outSum = out UInt(accumWidth bits)
    
  }
  io.outSum.simPublic()
  val x = Reg(UInt(inputWidth bits)) init(0)
  val w = Reg(UInt(inputWidth bits)) init(0)

  // this is not so nice, maybe try synchronizing the states and signals better
  when(io.stream){
    w := io.w
    x := io.x

  }

  val accumulator = Reg(UInt(accumWidth bits)) init(0)
  io.readDone := False
  val multResult = x * w

  when(io.clear) {
    accumulator := 0
  } elsewhen(io.enable) {

    accumulator := accumulator + multResult.resized
    io.readDone := True
  }


  /* when(beatCounter.willOverflowIfInc) { // If we just hit 64 beats (4 KB)
          writeAddress := 0
          goto(LOAD_W)
        } */

  // 4. Output wiring
  io.outSum := accumulator

}
