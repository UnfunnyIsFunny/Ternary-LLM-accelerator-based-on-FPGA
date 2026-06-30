package gemmacc.sim

import gemmacc._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi._
import spinal.lib.bus.amba4.axilite._
import gemmacc.src.TopLevel 
import gemmacc.coyote.AxiCoyote

class TopLevelWithCoyote(conf: SystemConfig, opcodes: OpCodes) extends Component {
  val io = new Bundle {
    // Expose the AXI-Lite control interface for the testbench
    val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
    
    // Expose the standard AXI4 memory interface for AxiMemorySim
    val mem = master(Axi4(conf.axiConfig))
  }

  val tGEMM = new TopLevel(conf, opcodes)
  val axiCoyote = new AxiCoyote(conf)

  // Connect Control
  tGEMM.io.axi_ctrl <> io.axi_ctrl

  // Connect Memory
  axiCoyote.io.mem <> io.mem

  // Connect Internal Coyote Streams
  tGEMM.io.sq_rd <> axiCoyote.io.sq_rd
  tGEMM.io.sq_wr <> axiCoyote.io.sq_wr
  tGEMM.io.cq_rd <> axiCoyote.io.cq_rd
  tGEMM.io.cq_wr <> axiCoyote.io.cq_wr
  //tGEMM.io.axis_card_recv <> axiCoyote.io.axis_card_recv
  //tGEMM.io.axis_card_send <> axiCoyote.io.axis_card_send
}
