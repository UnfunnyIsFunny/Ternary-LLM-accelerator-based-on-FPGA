package gemacc.src.sim.seq

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi._
import spinal.lib.fsm._


case class StoreCmdPayload(dataWidth: Int) extends Bundle {
  val address = UInt(48 bits)
  val data    = Bits(dataWidth bits)
  val strb    = Bits((dataWidth / 8) bits) //1 bit per byte
}

case class InstrFetch(dataWidth: Int = 512) extends Component {
  
  val axiConfig = Axi4Config(
    addressWidth = 48,
    dataWidth    = dataWidth,
    idWidth      = 4          
  )

  val io = new Bundle {
    val axiBus = master(Axi4(axiConfig))

    // Read IO
    val fetchCmd = slave(Stream(UInt(48 bits)))
    val fetchRsp = master(Flow(Bits(dataWidth bits)))

    // Write IO
    val storeCmd = slave(Stream(StoreCmdPayload(dataWidth)))
    val storeRsp = master(Flow(Bits(2 bits))) // Returns the AXI b.resp status
  }

  
  // AR (Address Read) Defaults
  io.axiBus.ar.valid := False
  io.axiBus.ar.addr  := io.fetchCmd.payload
  io.axiBus.ar.id    := 0
  io.axiBus.ar.len   := 0  
  io.axiBus.ar.size  := log2Up(dataWidth / 8) 
  io.axiBus.ar.burst := 1  
  io.axiBus.ar.lock  := 0
  io.axiBus.ar.cache := 0
  io.axiBus.ar.prot  := 0
  io.axiBus.ar.qos   := 0

  
  io.axiBus.r.ready  := False

  // AW (Address Write) Defaults
  io.axiBus.aw.valid := False
  io.axiBus.aw.addr  := io.storeCmd.payload.address
  io.axiBus.aw.id    := 0
  io.axiBus.aw.len   := 0  // 1 beat
  io.axiBus.aw.size  := log2Up(dataWidth / 8)
  io.axiBus.aw.burst := 1
  io.axiBus.aw.lock  := 0
  io.axiBus.aw.cache := 0
  io.axiBus.aw.prot  := 0
  io.axiBus.aw.qos   := 0

  // W (Write Data) Defaults
  io.axiBus.w.valid := False
  io.axiBus.w.data  := io.storeCmd.payload.data
  io.axiBus.w.strb  := io.storeCmd.payload.strb
  //io.axiBus.w.strb.setAll() // Enable all bytes for the write
  io.axiBus.w.last  := True // Single beat burst

  
  io.axiBus.b.ready := False

  // ==========================================
  //  DEFAULT INTERNAL IO ASSIGNMENTS
  // ==========================================
  io.fetchCmd.ready  := False
  io.fetchRsp.valid  := False
  io.fetchRsp.payload := io.axiBus.r.data

  io.storeCmd.ready  := False
  io.storeRsp.valid  := False
  io.storeRsp.payload := io.axiBus.b.resp

  
  val fsm = new StateMachine {
    val IDLE = new State with EntryPoint
    
    
    val READ_WAIT_DATA = new State
    
    
    val WRITE_DATA = new State
    val WRITE_RESP = new State

    IDLE.whenIsActive {
      
      when(io.fetchCmd.valid) {
        io.axiBus.ar.valid := True 
        
        when(io.axiBus.ar.ready) {
          io.fetchCmd.ready := True
          goto(READ_WAIT_DATA)
        }
      } 
      
      .elsewhen(io.storeCmd.valid) {
        io.axiBus.aw.valid := True

        when(io.axiBus.aw.ready) {
          goto(WRITE_DATA)
        }
      }
    }

    // --- READ LOGIC ---
    READ_WAIT_DATA.whenIsActive {
      io.axiBus.r.ready := True 
      
      when(io.axiBus.r.valid) {
        io.fetchRsp.valid := True
        
        when(io.axiBus.r.last) { 
          goto(IDLE)
        }
      }
    }

    // --- WRITE LOGIC ---
    WRITE_DATA.whenIsActive {
      io.axiBus.w.valid := True
      
      when(io.axiBus.w.ready) {
        io.storeCmd.ready := True 
        goto(WRITE_RESP)
      }
    }

    WRITE_RESP.whenIsActive {
      io.axiBus.b.ready := True
      
      when(io.axiBus.b.valid) {
        io.storeRsp.valid := True 
        goto(IDLE)
      }
    }
  }
}