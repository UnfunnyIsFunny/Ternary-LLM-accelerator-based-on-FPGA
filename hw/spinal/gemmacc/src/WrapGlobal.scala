package gemmacc.src
import spinal.core._
import spinal.lib._
import spinal.lib.bus.amba4.axilite.{AxiLite4, AxiLite4Config}
import gemmacc.coyote.{AXI4SR, ReqT, ack_t}
import gemmacc.{SystemConfig, OpCodes}

case class GlobalIO(conf: SystemConfig) extends Bundle {
  val axi_ctrl = slave(AxiLite4(AxiLite4Config(addressWidth = 64, dataWidth = 64)))
  val sq_rd = master Stream (ReqT())
  val sq_wr = master Stream (ReqT())
  val cq_rd = slave Stream (ack_t())
  val cq_wr = slave Stream (ack_t())
  
  // MULTI-CHANNEL AXI STREAMS
  val axis_card_recv = Vec(slave(AXI4SR()), conf.NUM_CHANNELS)
  val axis_card_send = Vec(master(AXI4SR()), conf.NUM_CHANNELS)
}

class WrapGlobal(conf: SystemConfig, opcodes: OpCodes) extends Component {
  val io = GlobalIO(conf)

  val core = new GlobalController(conf, opcodes)
  
  io.axi_ctrl <> core.io.axi_ctrl
  io.sq_rd <> core.io.sq_rd
  io.sq_wr <> core.io.sq_wr
  io.cq_rd <> core.io.cq_rd
  io.cq_wr <> core.io.cq_wr
  io.axis_card_recv <> core.io.axis_card_recv
  io.axis_card_send <> core.io.axis_card_send

 /*  // Rename IO for Coyote framework
  def renameIO(): Unit = {
    this.noIoPrefix()
    for (port <- this.getAllIo) {
      val newName = port.getName()
        .replaceAll("(_(a)?[wrb])_(payload_)?", "$1")
        .replaceAll("_payload_", "_")
        .replaceAll("sink_ready$", "sink_tready")
        .replaceAll("sink_valid$", "sink_tvalid")
        .replaceAll("src_ready$", "src_tready")
        .replaceAll("src_valid$", "src_tvalid")
      port.setName(newName)
    }
  }
  
  renameIO() */
}