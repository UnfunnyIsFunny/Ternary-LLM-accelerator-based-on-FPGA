package gemmacc

import gemmacc.sim._
import gemmacc.src._

import spinal.core._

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

    println("Starting HDL Generation...")

    AcceleratorSpinalConfig.generateVerilog {
      // 1. GENERATE THE BARE TOPLEVEL FOR HARDWARE!
      val top = new TopLevel(sysConf)
      
      // 2. Keep the name matching what the SV wrapper expects
      top.setDefinitionName("CoyoteAcceleratorTop")
      
      top
    }
    
    println("Verilog generation complete! Check the hw/gen/ directory.")
  }
}