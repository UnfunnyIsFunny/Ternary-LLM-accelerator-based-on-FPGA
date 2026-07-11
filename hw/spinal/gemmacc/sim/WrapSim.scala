package gemmacc.sim

import gemmacc._

import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axi._
import spinal.lib.bus.amba4.axilite._
import gemmacc.src.WrapGlobal 
import gemmacc.coyote.AxiCoyote
import gemmacc.src.WrapGlobal

class ToplevelSim(conf: SystemConfig, opcodes: OpCodes) extends Component {
  val io = new Bundle {
    // Expose the AXI-Lite control interface for the testbench
    val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
    
    // Expose the standard AXI4 memory interface for AxiMemorySim
    val mem = master(Axi4(conf.axiConfig))
  }

  val globalController = new WrapGlobal(conf, opcodes)
  val axiCoyote = new AxiCoyote(conf)

  // Connect Control
  globalController.io.axi_ctrl <> io.axi_ctrl

  // Connect Memory
  axiCoyote.io.mem <> io.mem

  // Connect Internal Coyote Streams
  //currently sim only supports single channel
  globalController.io.sq_rd <> axiCoyote.io.sq_rd
  globalController.io.sq_wr <> axiCoyote.io.sq_wr
  globalController.io.cq_rd <> axiCoyote.io.cq_rd
  globalController.io.cq_wr <> axiCoyote.io.cq_wr
  globalController.io.axis_card_recv(0) <> axiCoyote.io.axis_card_recv
  globalController.io.axis_card_send(0) <> axiCoyote.io.axis_card_send
}
