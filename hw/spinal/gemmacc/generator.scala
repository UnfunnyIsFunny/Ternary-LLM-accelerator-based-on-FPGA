package gemmacc

import gemmacc.sim._
import gemmacc.src._

import spinal.core._
import scala.io.Source
import java.io.{File, PrintWriter}
import java.nio.file.{Files, Paths}
import java.nio.charset.StandardCharsets

object AcceleratorSpinalConfig extends SpinalConfig(
  targetDirectory = "hw/gen/", 
  defaultConfigForClockDomains = ClockDomainConfig(
    resetKind = SYNC,
    resetActiveLevel = LOW 
  )
)

object GenerateAccelerator {
  def main(args: Array[String]): Unit = {
    val sysConf = new SystemConfig {} 
    val opcodes = new OpCodes{}
    println("Starting HDL Generation...")

    AcceleratorSpinalConfig.generateVerilog {
      // 1. GENERATE THE BARE TOPLEVEL FOR HARDWARE!
      val top = new WrapGlobal(sysConf, opcodes)
      
      // 2. Keep the name matching what the SV wrapper expects
      top.setDefinitionName("CoyoteAcceleratorTop")
      
      top
    }
    
    println("Verilog generation complete! Check the hw/gen/ directory.")

/*     val filePath = Paths.get("hw/gen/CoyoteAcceleratorTop.v")
    
    val verilog = new String(Files.readAllBytes(filePath), StandardCharsets.UTF_8)

    val patchedVerilog = verilog.replace("ctrl_", "assign ctrl_readAddressMasked  = (ctrl_readDataStage_payload_addr & (64'h000000000000FFFF));")
    patchedVerilog := patchedVerilog.replace("ctrl_","assign ctrl_writeAddressMasked = (io_axi_ctrl_aw_payload_addr &    (64'h000000000000FFFF));")
    
    Files.write(filePath, patchedVerilog.getBytes(StandardCharsets.UTF_8)) */
    val originalFile = new File("hw/gen/CoyoteAcceleratorTop.v")
    val tempFile = new File("temp.txt")

    val prefixToFind1 = "  assign ctrl_readAddressMasked"
    val prefixToFind2 = "  assign ctrl_writeAddressMasked"
    val newLine1 = "  assign ctrl_readAddressMasked  = (ctrl_readDataStage_payload_addr & (64'h000000000000FFFF));"
    val newLine2 = "  assign ctrl_writeAddressMasked = (io_axi_ctrl_aw_payload_addr &    (64'h000000000000FFFF));"

    val source = Source.fromFile(originalFile, "UTF-8")
    val writer = new PrintWriter(tempFile)

    try {
      for (line <- source.getLines()) {
        if (line.startsWith(prefixToFind1)) {
          writer.println(newLine1) // Write the completely new line
        }
        else if (line.startsWith(prefixToFind2)) {
          writer.println(newLine2) // Write the completely new line
        } else {
          writer.println(line)          // Keep the original line
        }
      }
    } finally {
      source.close()
      writer.close()
    }

    // Swap the temp file with the original file
    if (originalFile.delete()) {
      tempFile.renameTo(originalFile)
    } else {
      println("Failed to delete the original file.")
    }
  }
  
}