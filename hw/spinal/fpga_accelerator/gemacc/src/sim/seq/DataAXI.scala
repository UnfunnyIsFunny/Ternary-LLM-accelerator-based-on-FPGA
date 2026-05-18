package gemacc.src.sim.seq
import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi._
import spinal.lib.fsm._

case class InstrFetch(dataWidth: Int = 512) extends Component {
  
  val axiConfig = Axi4Config(
    addressWidth = 48,
    dataWidth    = dataWidth,
    idWidth      = 4          // Required for AXI4
  )

  val io = new Bundle {
    val axiBus = master(Axi4(axiConfig))

    val fetchCmd = slave(Stream(UInt(48 bits)))
    val fetchRsp = master(Flow(Bits(dataWidth bits)))
  }

 
  io.axiBus.aw.setIdle()
  io.axiBus.w.setIdle()
  io.axiBus.b.ready := False

  io.axiBus.ar.valid := False
  io.axiBus.ar.addr  := io.fetchCmd.payload
  io.axiBus.ar.id    := 0
  io.axiBus.ar.len   := 0  // len = 0 means exactly 1 beat (a single word)
  io.axiBus.ar.size  := log2Up(dataWidth / 8) // Number of bytes per beat
  io.axiBus.ar.burst := 1  // INCR mode 
  io.axiBus.ar.lock  := 0
  io.axiBus.ar.cache := 0
  io.axiBus.ar.prot  := 0
  io.axiBus.ar.qos   := 0

  io.axiBus.r.ready  := False


  io.fetchCmd.ready  := False
  io.fetchRsp.valid  := False
  io.fetchRsp.payload := io.axiBus.r.data

  val fsm = new StateMachine {
    val IDLE = new State with EntryPoint
    val WAIT_DATA = new State

    IDLE.whenIsActive {
      when(io.fetchCmd.valid) {
        io.axiBus.ar.valid := True 
        
        when(io.axiBus.ar.ready) {
          io.fetchCmd.ready := True
          goto(WAIT_DATA)
        }
      }
    }

    WAIT_DATA.whenIsActive {
      io.axiBus.r.ready := True 
      
      when(io.axiBus.r.valid) {
        io.fetchRsp.valid := True
        
        when(io.axiBus.r.last) { 
          goto(IDLE)
        }
      }
    }
  }
}