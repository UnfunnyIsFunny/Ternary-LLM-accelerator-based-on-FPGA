package gemmacc.sim
import gemmacc._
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
import spinal.core._


object TopLevelTestbench{
  def main(args: Array[String]): Unit = {
  
  val venvPython = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/venv/bin/python"

  // Safely parse positional arguments from run_sim.sh ($M $N $K)
  // Fall back to default config sizes if run directly without arguments
  val arg_M = if(args.length >= 3) args(0).toInt else 32
  val arg_N = if(args.length >= 3) args(1).toInt else 32
  val arg_K = if(args.length >= 3) args(2).toInt else 32

  implicit val tconf: SystemConfig = new SystemConfig {
    override val M: Int = arg_M
    override val N: Int = arg_N
    override val K: Int = arg_K
  }
  implicit val opcodes: OpCodes = new OpCodes{}

  SimConfig
    .withVerilator                         // Ensure Verilator backend is explicitly selected
    .addSimulatorFlag("--threads")         // 1. ENABLE MULTI-THREADING
    .addSimulatorFlag("16")
    .addSimulatorFlag("-O3")  
    //.withFstWave 
    .withConfig(
     SpinalConfig(
          verbose = false   // <-- Disable verbose HDL generation output
        )
    ).compile(new TopLevelWithCoyote(tconf, opcodes)).doSim { dut =>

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
    // Assuming TopLevel is wrapped appropriately or exposes io.mem for simulation
    val axiMem = AxiMemorySim(dut.io.mem, dut.clockDomain, axiConfig)
    axiMem.start()

    dut.io.axi_ctrl.aw.valid #= false
    dut.io.axi_ctrl.w.valid  #= false
    dut.io.axi_ctrl.ar.valid #= false
    dut.io.axi_ctrl.b.ready  #= false
    dut.io.axi_ctrl.r.ready  #= false
    writeAxiLite(0x00, 0)  // ensure Ap_start is 0 

    for(testIdx <- 0 until num_tests){
      dut.clockDomain.waitSampling(5)

      // --- CRITICAL FIX: Extract Dimensions dynamically from SBT Args ---
      val MATRIX_SIZE_M = if(args.length >= 3) args(0).toInt else tconf.M
      val MATRIX_SIZE_N = if(args.length >= 3) args(1).toInt else tconf.N
      val MATRIX_SIZE_K = if(args.length >= 3) args(2).toInt else tconf.K

      val M_TILE = tconf.M_TILE
      val K_TILE = tconf.K_TILE
      val N_TILE = tconf.N_TILE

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
      //println(s"--- Test $testIdx: Saving Test Matrices to Disk ---")
      writeMatrixToFile(s"$working_dir/x_matrix_$testIdx.txt", matrixX)
      writeMatrixToFile(s"$working_dir/w_matrix_$testIdx.txt", matrixW)

      val x_file = "x_matrix.bin"
      val w_file = "w_matrix.bin"

      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(x_file)))) { out => 
        val M_TILES = math.ceil(MATRIX_SIZE_M.toDouble / M_TILE).toInt
        val K_TILES = math.ceil(MATRIX_SIZE_K.toDouble / K_TILE).toInt
        
        for (m_tile <- 0 until M_TILES; k_tile <- 0 until K_TILES) {
          for (i <- 0 until M_TILE; j <- 0 until K_TILE) {
            val global_m = m_tile * M_TILE + i
            val global_k = k_tile * K_TILE + j
            
            // Pad with zeros if dimensions aren't perfectly divisible by tile size
            val v = if (global_m < MATRIX_SIZE_M && global_k < MATRIX_SIZE_K) matrixX(global_m)(global_k) else 0.toByte
            out.writeByte(v) 
          }
        }
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => {} //println(s"Matrix successfully saved to $x_file (Tiled Format)")
      )
      
      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(w_file)))) { out => 
        val K_TILES = math.ceil(MATRIX_SIZE_K.toDouble / K_TILE).toInt
        val N_TILES = math.ceil(MATRIX_SIZE_N.toDouble / N_TILE).toInt
        
        for (k_tile <- 0 until K_TILES; n_tile <- 0 until N_TILES) {
          for (i <- 0 until K_TILE; j <- 0 until N_TILE) {
            val global_k = k_tile * K_TILE + i
            val global_n = n_tile * N_TILE + j
            
            val v = if (global_k < MATRIX_SIZE_K && global_n < MATRIX_SIZE_N) matrixW(global_k)(global_n) else 0.toByte
            out.writeByte(v) 
          }
        }
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => {} //println(s"Matrix successfully saved to $w_file (Tiled Format)")
      )
    
      axiMem.memory.loadBinary(address = CURRENT_ADDR, file = x_file)

      val X_BASE_ADDR = CURRENT_ADDR
      CURRENT_ADDR += 4194304 
      val W_BASE_ADDR = CURRENT_ADDR
      
      axiMem.memory.loadBinary(address = CURRENT_ADDR, file = w_file)

      CURRENT_ADDR += 4194304
      val Y_BASE_ADDR = CURRENT_ADDR
      
      //println("--- Configuring HBM Base Addresses via AXI-Lite ---")
      println(s"--- Configuring Matrix Dimensions: M=$MATRIX_SIZE_M, N=$MATRIX_SIZE_N, K=$MATRIX_SIZE_K ---")
      writeAxiLite(0x30, MATRIX_SIZE_M)
      writeAxiLite(0x38, MATRIX_SIZE_N)
      writeAxiLite(0x40, MATRIX_SIZE_K)

      if(testIdx == 0){
        // Ensure space for Y matrix based on Tiled footprint
        val y_padded_size = math.ceil(MATRIX_SIZE_M.toDouble/M_TILE).toInt * math.ceil(MATRIX_SIZE_N.toDouble/N_TILE).toInt * M_TILE * N_TILE * (tconf.YdataBits/8)
        CURRENT_ADDR += y_padded_size
        
        val INST_BASE_ADDR = CURRENT_ADDR
        //println("Compiling instructions..")
        try {
          // FIX: Pass BOTH the Base Addresses AND the M N K dimensions so sys.argv alignments match in Python
          val pythonOutput = Seq(venvPython, "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/compiler.py", "sim",   
                                 tconf.M.toString, tconf.N.toString, tconf.K.toString).!!
          0
          //println("Compiler finished.")
        } catch {
          case e: RuntimeException => println(s"Error running script: ${e.getMessage}")
        }
       
        axiMem.memory.loadBinary(address = CURRENT_ADDR, file = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/output/output.bin")
  
        val instr_file = new File("/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/output/output.bin")
        val instr_payload_size = instr_file.length()
        writeAxiLite(0x70, instr_payload_size.toInt/(16)) // Optional if instr_size reg exist, divide by 16 to get instruction count

        CURRENT_ADDR = CURRENT_ADDR + instr_payload_size.toInt 
        writeAxiLite(0x28, INST_BASE_ADDR)
      }
      
      writeAxiLite(0x10, X_BASE_ADDR)
      writeAxiLite(0x18, W_BASE_ADDR)
      writeAxiLite(0x20, Y_BASE_ADDR)

      writeAxiLite(0x00, 1) 
      writeAxiLite(0x00, 0) 
      dut.clockDomain.waitSampling()
      
      var isRunning = false
      var isDone = false

      while (!isDone) {
        val status = readAxiLite(0x00)
        val ap_idle = (status & 0x4) != 0

        if (!isRunning && !ap_idle) {
          isRunning = true
        } 
        else if (isRunning && ap_idle) {
          isDone = true 
        } 
        else {
          dut.clockDomain.waitSampling(10) 
        }
      }
  
      dut.clockDomain.waitSampling(50)
      
      val y_bytes = tconf.YdataBits / 8
      val M_TILES = math.ceil(MATRIX_SIZE_M.toDouble / M_TILE).toInt
      val N_TILES = math.ceil(MATRIX_SIZE_N.toDouble / N_TILE).toInt
      
      val actualMatrixY = Array.ofDim[Int](MATRIX_SIZE_M, MATRIX_SIZE_N)
      var y_offset = 0

      for (m_tile <- 0 until M_TILES; n_tile <- 0 until N_TILES) {
        for (i <- 0 until M_TILE; j <- 0 until N_TILE) {
          val global_m = m_tile * M_TILE + i
          val global_n = n_tile * N_TILE + j
          
          val rawResult = axiMem.memory.readBigInt(Y_BASE_ADDR + y_offset, length = y_bytes)
          
          if (global_m < MATRIX_SIZE_M && global_n < MATRIX_SIZE_N) {
            actualMatrixY(global_m)(global_n) = rawResult.toInt
          }
          print(rawResult.toInt)
          print(" ")

          y_offset += y_bytes
        }
        println()
      }

      var errors = 0
      for(i <- 0 until MATRIX_SIZE_M){
        for(j <- 0 until MATRIX_SIZE_N){
          val result = actualMatrixY(i)(j)
          if (result != expectedMatrixY(i)(j)) {
            errors += 1
          }
        }
      }
      
      if (errors == 0) {
          println(s"Test ${testIdx + 1}/$num_tests passed. Matrices match perfectly!")
      } else {
          println(s"Test ${testIdx + 1}/$num_tests FAILED with $errors mismatches.")
      }
    }
    
    println(s"FPGA Hardware Time: ${simTime() / 1000} ns")
  }
}
}