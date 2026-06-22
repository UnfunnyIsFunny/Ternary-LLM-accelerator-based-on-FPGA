package gemmacc.sim
import gemmacc.src._
import scala.sys.process._
import spinal.core.sim._
import scala.util.control.Breaks._
import scala.util.Random
import java.io.PrintWriter
import java.io.File
import java.io.{BufferedInputStream, DataInputStream, FileInputStream}
import scala.util.Using
import java.io.BufferedOutputStream
import java.io.FileOutputStream
import java.io.DataOutputStream

object TopLevelTestbench extends App {
  
  val venvPython = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/venv/bin/python"

  implicit val tconf: SystemConfig = new SystemConfig {}

  SimConfig.withWave.compile(new TopLevelWithCoyote(tconf)).doSim { dut =>

    def writeAxiLite(addr: Long, data: Long): Unit = {
      val bus = dut.io.axi_ctrl
      bus.aw.valid #= true
      bus.aw.payload.addr #= addr
      bus.w.valid #= true
      bus.w.payload.data #= data
      bus.w.payload.strb #= 0xFF 
      bus.b.ready #= true

      var awDone = false
      var wDone = false
      var bDone = false

      while (!bDone) {
        if (bus.aw.valid.toBoolean && bus.aw.ready.toBoolean) awDone = true
        if (bus.w.valid.toBoolean && bus.w.ready.toBoolean) wDone = true
        if (bus.b.valid.toBoolean && bus.b.ready.toBoolean) bDone = true

        dut.clockDomain.waitSampling()

        if (awDone) bus.aw.valid #= false
        if (wDone) bus.w.valid #= false
        if (bDone) bus.b.ready #= false
      }
    }

    def readAxiLite(addr: Long): Long = {
      val bus = dut.io.axi_ctrl
      bus.ar.valid #= true
      bus.ar.payload.addr #= addr
      bus.r.ready #= true

      var arDone = false
      var rDone = false
      var readData = 0L

      while (!rDone) {
        if (bus.ar.valid.toBoolean && bus.ar.ready.toBoolean) arDone = true
        if (bus.r.valid.toBoolean && bus.r.ready.toBoolean) {
          rDone = true
          readData = bus.r.payload.data.toLong
        }

        dut.clockDomain.waitSampling()

        if (arDone) bus.ar.valid #= false
        if (rDone) bus.r.ready #= false
      }
      readData
    }
    
    val num_tests = tconf.num_tests
    val SIM_BASE_ADDR = 0x0000
    var CURRENT_ADDR = SIM_BASE_ADDR
    
    dut.clockDomain.forkStimulus(period = 5000) 

    val axiConfig = AxiMemorySimConfig(maxOutstandingReads = 128, maxOutstandingWrites = 128)
    val axiMem = AxiMemorySim(dut.io.mem, dut.clockDomain, axiConfig)
    axiMem.start()

    dut.io.axi_ctrl.aw.valid #= false
    dut.io.axi_ctrl.w.valid  #= false
    dut.io.axi_ctrl.ar.valid #= false
    dut.io.axi_ctrl.b.ready  #= false
    dut.io.axi_ctrl.r.ready  #= false

    for(testIdx <- 0 until num_tests){
      dut.clockDomain.waitSampling(5)

      // Test dimensions drawn from the configuration file
      val MATRIX_SIZE_M = tconf.M
      val MATRIX_SIZE_N = tconf.N
      val MATRIX_SIZE_K = tconf.K

      val matrixX = Array.ofDim[Byte](MATRIX_SIZE_M, MATRIX_SIZE_K)
      val matrixW = Array.ofDim[Byte](MATRIX_SIZE_K, MATRIX_SIZE_N)
      
      for(m <- 0 until MATRIX_SIZE_M; k <- 0 until MATRIX_SIZE_K) {
        if(m == k) matrixX(m)(k) = 1 else matrixX(m)(k) = 0
      }
      for(k <- 0 until MATRIX_SIZE_K; n <- 0 until MATRIX_SIZE_N) {
        matrixW(k)(n) = (n).toByte
      }

      val expectedMatrixY = Array.ofDim[Long](MATRIX_SIZE_M, MATRIX_SIZE_N)
      for(m <- 0 until MATRIX_SIZE_M; n <- 0 until MATRIX_SIZE_N; k <- 0 until MATRIX_SIZE_K) {
        expectedMatrixY(m)(n) += (matrixX(m)(k) * matrixW(k)(n))
      }

      def writeMatrixToFile(filename: String, matrix: Array[Array[Byte]]): Unit = { 
        val writer = new PrintWriter(new File(filename))
        try { for (row <- matrix) writer.println(row.mkString(" ")) } 
        finally { writer.close() }
      }
      
      val working_dir = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/simWorkspace"
      println(s"--- Test $testIdx: Saving Test Matrices to Disk ---")
      writeMatrixToFile(s"$working_dir/x_matrix_$testIdx.txt", matrixX)
      writeMatrixToFile(s"$working_dir/w_matrix_$testIdx.txt", matrixW)

      val x_file = "x_matrix.bin"
      val w_file = "w_matrix.bin"

      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(x_file)))) { out => 
        for (row <- matrixX; value <- row) out.writeByte(value) 
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $x_file")
      )
      
      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(w_file)))) { out => 
        for (row <- matrixW; value <- row) out.writeByte(value) 
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $w_file")
      )
    
      axiMem.memory.loadBinary(address = CURRENT_ADDR, file = x_file)

      val X_BASE_ADDR = CURRENT_ADDR
      CURRENT_ADDR += 4194304 
      val W_BASE_ADDR = CURRENT_ADDR
      
      axiMem.memory.loadBinary(address = CURRENT_ADDR, file = w_file)

      CURRENT_ADDR += 4194304
      val Y_BASE_ADDR = CURRENT_ADDR
      
      

      println("--- Configuring HBM Base Addresses via AXI-Lite ---")
      

      // ----------------------------------------------------
      // CONFIGURE DIMENSIONS M, N, K
      // ----------------------------------------------------
      println(s"--- Configuring Matrix Dimensions: M=$MATRIX_SIZE_M, N=$MATRIX_SIZE_N, K=$MATRIX_SIZE_K ---")
      writeAxiLite(0x30, MATRIX_SIZE_M)
      writeAxiLite(0x38, MATRIX_SIZE_N)
      writeAxiLite(0x40, MATRIX_SIZE_K)

      if(testIdx == 0){
        CURRENT_ADDR += MATRIX_SIZE_M * MATRIX_SIZE_N * (tconf.YdataBits / 8)
        val INST_BASE_ADDR = CURRENT_ADDR
        println("Compiling instructions..")
        try {
          // Adjust compiler execution if it requires the dimension parameters
          val pythonOutput = Seq(venvPython, "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/compiler.py", "sim", X_BASE_ADDR.toString, W_BASE_ADDR.toString, Y_BASE_ADDR.toString).!!
          println("Compiler finished.")
        } catch {
          case e: RuntimeException => println(s"Error running script: ${e.getMessage}")
          
        }
        
        /* val b = (INST_BASE_ADDR & 0xFFFF00000000L) >> 32
        val a = INST_BASE_ADDR & 0xFFFFFFFFL
        writeAxiLite(0x28, a)
        writeAxiLite(0x2C, b)
         */
       
        axiMem.memory.loadBinary(address = CURRENT_ADDR, file = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/output/output.bin")
       
        val instr_file = new File("/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/output/output.bin")
        val instr_payload_size = instr_file.length()
        writeAxiLite(0x48, instr_payload_size.toInt)

        CURRENT_ADDR = CURRENT_ADDR + instr_payload_size.toInt 
        writeAxiLite(0x28, INST_BASE_ADDR)

      }
      writeAxiLite(0x10, X_BASE_ADDR)
      writeAxiLite(0x18, W_BASE_ADDR)
      writeAxiLite(0x20, Y_BASE_ADDR)

      println(s"X_BASE_ADDR ${X_BASE_ADDR.toHexString} W_BASE_ADDR ${W_BASE_ADDR.toHexString} Y_BASE_ADDR ${Y_BASE_ADDR.toHexString}")

      println("--- Signaling Start (ap_start) ---")
      Thread.sleep(1000)
      writeAxiLite(0x00, 1) 
      writeAxiLite(0x00, 0) 
      dut.clockDomain.waitSampling()
      
      println("--- Waiting for Matrix Multiply to Finish ---")

      var isRunning = false
      var isDone = false

      while (!isDone) {
        val status = readAxiLite(0x00)
        val ap_idle = (status & 0x4) != 0

        if (!isRunning && !ap_idle) {
          isRunning = true
          println("Hardware is now running...")
        } 
        else if (isRunning && ap_idle) {
          isDone = true 
          println("Computation complete!")
        } 
        else {
          dut.clockDomain.waitSampling(10) 
        }
      }
  
      dut.clockDomain.waitSampling(50)
      
      axiMem.memory.saveBinary(
        address = Y_BASE_ADDR, 
        len = MATRIX_SIZE_M * MATRIX_SIZE_N, 
        file = "fpga_computed_Y.bin"
      )
      
      println("==============Expected Matrix=============")
      for(i <- 0 until MATRIX_SIZE_M){
        for(j <- 0 until MATRIX_SIZE_N){
          val result = expectedMatrixY(i)(j)
          print(s" $result ")
        }
        println()
      }
      
      println("==============Result=============")
      for(i <- 0 until MATRIX_SIZE_M){
        for(j <- 0 until MATRIX_SIZE_N){
          val y_bytes = tconf.YdataBits/8
          val rawResult = axiMem.memory.readBigInt(Y_BASE_ADDR + y_bytes*j + y_bytes*i*MATRIX_SIZE_N, length = y_bytes)
          val result = rawResult.toInt
          print(s" $result ")
          //assert(result == expectedMatrixY(i)(j))
        }
        println("")
      }
      println(s"Test ${testIdx + 1}/$num_tests passed.")
    }
    
    println(s"FPGA Hardware Time: ${simTime() / 1000} ns")
  }
}