package gemacc.src.sim.seq

import gemacc.src.sim.seq.PingPongBuffer
import gemacc.src.sim.seq.PE
import gemacc.src.sim.seq.Params
import gemacc.src.sim.seq.TileTree
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._
import scala.util.control.Breaks._
import scala.util.Random
import java.io.PrintWriter
import java.io.File



// TO:DO 
// inputType from TileIO, change it for X, W and Y
// set up buffer and PE's for mapping
class TopLevel(conf: SystemConfig) extends Component {


  val K_TILE = conf.K_TILE
  val N_TILE = conf.N_TILE
  val M_TILE = conf.M_TILE
  val BUS_WIDTH = conf.BUS_WIDTH
  val INST_WIDTH = conf.INST_WIDTH
  val NUM_PE = conf.NUM_PE

  val dataWidth = conf.wTileIOChunk         
  val bytesPerBeat = dataWidth / 8  
  
  val packReg     = Reg(Bits(dataWidth bits)) init(0)
  val writeAddress = Reg(UInt(log2Up(64) bits)) init(0)
  

  
  val io = new Bundle {
    val tile = new TilePEIO(conf)

    val dataReady = out Bool()
    val readTarget = out Bool()
    val writeTarget = out Bool()
    val finalSum = out Vec(Vec(UInt(32 bits), N_TILE), M_TILE)
    val x = out Vec(Vec(UInt(8 bits), K_TILE), M_TILE)
    val w = out Vec(Vec(UInt(8 bits), N_TILE), K_TILE)
    val enable = out Bool()
    val startAccumulate = out Bool()
    val writeDone = out Bool()
    val reachedWait = out Bool()
    val reachedLoad = out Bool()
    val instData = in Bits((BUS_WIDTH / INST_WIDTH) bits) // inst_width is 128 bits, so we may load 4 instructions from the global buffer in 1 beat
    val instWriteAddr = in UInt(log2Up(INST_COUNT) bits)
    val instWriteEnable = in Bool()
  }

  io.tile.outputData.valid := False
  io.tile.outputData.payload := packReg
  io.tile.outputRow := 0
  io.tile.outputCol := 0
  io.tile.outputNum := 0
  io.tile.compStart := False
  io.tile.compEnd := False

  io.writeDone := False
  io.reachedWait := False
  io.reachedLoad := False
  io.startAccumulate := False

  val ppBuf = new PingPongBuffer()
  val tileTree = new TileTree(N_TILE=N_TILE, M_TILE=M_TILE, NUM_PE=NUM_PE)

  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = INST_COUNT)
  instBuf.write(address = io.instWriteAddr, data = io.writeDataY, enable = io.instWriteEnable)
  val pc = Counter(INST_COUNT) // program counter 
  val currInst = Reg(Bits(INST_WIDTH bits))
  
  val decodedInst = Decode(currInst) //Decode is from Config
  
  var N = conf.N
  var K = conf.K
  var M = conf.M
  //val cnt_N = Counter(N / N_TILE)
  //val cnt_K = Counter(K / K_TILE) 
  //val cnt_M = Counter(M / M_TILE)

  val cnt_buf = Reg(UInt(log2Up(conf.numTiles) bits)) init(0)
  //val local_cnt_buf = Reg(UInt(log2Up(bufSize)+1 bits)) init(0)
  cnt_buf.simPublic()

  val bufferDrained = Bool()
  bufferDrained := cnt_buf === conf.numTiles-1

  ppBuf.io.start := io.tile.loadStart
  ppBuf.io.dataIn << io.tile.inputData 

  io.enable := False
  
  val matmulFinished = Bool()
  matmulFinished := cnt_K.willOverflowIfInc && cnt_N.willOverflowIfInc && cnt_M.willOverflowIfInc

  val accumulateDone = tileTree.io.accumulateDone

  val dataStreamedToPE = RegInit(False) 
  dataStreamedToPE.simPublic()

  val dataWasReady = RegInit(False) 
  dataWasReady.simPublic()

  io.dataReady := ppBuf.io.dataReady
  io.readTarget := ppBuf.io.readTarget
  io.writeTarget := ppBuf.io.writeTarget

  val writeData = packReg
  packReg.simPublic()

  val w_word = Bits((K_TILE * N_TILE * conf.WdataBits) bits)
  val x_word = Bits((PM_TILE * K_TILE * conf.XdataBits) bits)
  ppBuf.io.writeAddressY := writeAddress
  ppBuf.io.writeDataY    := packReg
  
  ppBuf.io.readAddress := cnt_buf

  tileTree.io.startAccumulate := io.startAccumulate

  when(!io.readTarget) {
      w_word := ppBuf.io.readDataW1
      x_word := ppBuf.io.readDataX1
  } otherwise {
      w_word := ppBuf.io.readDataW2
      x_word := ppBuf.io.readDataX2
  }

  val x_flat = x_word.subdivideIn(8 bits).map(_.asUInt)
  val w_flat = w_word.subdivideIn(8 bits).map(_.asUInt)

  val x_tile = Vec(
    for(m <- 0 until M_TILE) yield {
      Vec(
        for(k <- 0 until K_TILE) yield x_flat(m * K_TILE + k)
      )
    }
  )
  val w_tile = Vec(
    for(k <- 0 until K_TILE) yield {
      Vec(
        for(n <- 0 until N_TILE) yield w_flat(k * N_TILE + n)
      )
    }
  )

  io.w := w_tile
  io.x := x_tile
  val peArray = Array.ofDim[PE](NUM_PE, NUM_PE)  
  val syncPE = Array.ofDim[Bool](NUM_PE, NUM_PE)  

  // square PE matrix init, may be rectangular 
  for (i <- 0 until NUM_PE){
    peArray(i) = new Array[PE](NUM_PE)
    syncPE(i) = new Array[Bool](NUM_PE)
    for (j <- 0 until NUM_PE){
      val PE_i = new PE(inputWidthX = 8, inputWidthW = 8 accumWidth = 32)
      syncPE(i)(j) := Bool()
      syncPE(i)(j) := False
      PE_j.io.x_tile := x_tile
      PE_j.io.w_tile := w_tile
      PE_j.io.enable := syncPE(i)(j)
      PE_j.io.clear := io.tile.loadStart 
      peArray(i)(j) = PE_j
    }
  }

  tileTree.io.tileOutputs := Vec(peArray.map(_.io.outputTile))

  val stream = Vec(peArray.map(_.io.stream))
  stream.foreach(_ := False)

  when(io.dataReady) {
    dataWasReady := True
  }

  val allcomputeDones = Vec(peArray.map(_.io.computeDone))
  val allReadDones = Vec(peArray.map(_.io.readDone))
  
  val globalcomputeDone = allcomputeDones.asBits.andR
  val readDone = allReadDones.asBits.orR

  ppBuf.io.readDone := globalcomputeDone

  io.finalSum := tileTree.io.finalSumTile

  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val LOADING = new State
    val FETCH = new State
    val DECODE = ne State
    val WAIT_PE = new State
    val WAIT_ACCUM = new State
    val DRAIN_Y = new State
    val FLUSH_Y = new State
    val NEXT = new State
    val DONE = new State

    //to-do: add instruction fetching phase in the beginning!
    
    IDLE.whenIsActive {
        when(matmulFinished){
            goto(DONE)
        }
        .elsewhen(io.tile.loadStart){ 
            goto(LOADING)
        }
    }
    FETCH.whenIsActive{
      currInst := instBuf.readAsync(pc)
      goto(DECODE)

    }
    DECODE.whenIsActive{
      pc.increment()
      switch(decodedInst.opcode) {
        is(0) {
            // Handle NOP
        }
        is(conf.LOAD_PP) {
          
        }
        is(conf.STORE_PP) {
        }
    
	      is(conf.SEND_TO_PE){

        }
	      is(conf.SEND_TO_PE_COL){

        }
	      is(conf.SEND_TO_PE_ROW){

        }
	      is(conf.GET_FROM_PE){

        }
        is(conf.SYNC_PE){
          
        }
        is(conf.WAIT_FINISHED){
          
        }
        
	      is(conf.SEND_TO_ACC){

        }
        is(conf.WAIT_ACC){
          
        }
      	is(conf.END){

        }
        default {
        
        }
    }

    }
    LOADING.whenIsActive{
        io.reachedLoad := True
        stream(currentPE) := True
    
        when(bufferDrained && !currentPE.willOverflowIfInc){
            cnt_buf := 0    
            goto(DRAIN_Y) 
        }
        .elsewhen(currentPE.willOverflowIfInc){
          cnt_buf := cnt_buf + 1
          goto(WAIT_PE)
        }
        .elsewhen(io.dataReady && cnt_buf === 0 || io.dataReady && readDone || cnt_buf > 0 && readDone){
          cnt_buf := cnt_buf + 1
          //local_cnt_buf := local_cnt_buf + 1
          cnt_K.increment()

          currentPE.increment()
      
          goto(LOADING)
        }
    }

    WAIT_PE.whenIsActive{
        io.reachedWait := True
        io.enable := True
        io.tile.compStart := True 

        when(globalcomputeDone){
            goto(WAIT_ACCUM)
        }
    }

    WAIT_ACCUM.whenIsActive{
        currentPE := 0
        io.startAccumulate := True
        io.tile.compStart := True  

        when(accumulateDone){ 
          when(cnt_K.willOverflowIfInc) {
             cnt_K.clear()
             goto(DRAIN_Y)
          } otherwise {
             goto(LOADING)
          }
        }
    }

    DRAIN_Y.whenIsActive{
        packReg := io.finalSum.asBits 
        io.tile.outputData.valid := True 

        cnt_N.increment()
        when(cnt_N.willOverflowIfInc) {
            cnt_N.clear()
            cnt_M.increment()
            
            when(cnt_M.willOverflowIfInc) {
                cnt_M.clear()
                goto(FLUSH_Y)
            } otherwise {
                goto(LOADING)
            }
        } otherwise {
            goto(LOADING)
        }
    }
    FLUSH_Y.whenIsActive {
        goto(DONE)
    }

    DONE.whenIsActive{
      io.writeDone := True
      io.tile.compEnd := True 

      when(!io.tile.loadStart) { 
        goto(IDLE)
      }
    }
  }
  
  val isDraining = fsm.isActive(fsm.DRAIN_Y)
  tileTree.io.clear := isDraining
  
  val writeEnableY1 = RegNext(isDraining && !io.readTarget) init(False) 
  val writeEnableY2 = RegNext(isDraining && io.readTarget) init(False) 

  ppBuf.io.writeEnableY1 := writeEnableY1
  ppBuf.io.writeEnableY2 := writeEnableY2
  ppBuf.bufferY1.simPublic()
  ppBuf.bufferY2.simPublic()

  when(writeEnableY1 || writeEnableY2) {
      writeAddress := writeAddress + 1
  }
}

object TopLevelTestbench extends App {
  
  val testConfig = new SystemConfig {
    override val wTileIOChunk = 512 
  }

  SimConfig.withWave.compile(new TopLevel(testConfig)).doSim { dut =>
    
    val num_tests = 1
    var success = 0
    
    dut.clockDomain.forkStimulus(period = 10)
    
    for(testIdx <- 0 until num_tests){
      
      dut.io.tile.loadStart #= false
      dut.io.tile.inputData.valid #= false
      dut.io.tile.inputData.payload #= 0
      dut.clockDomain.waitSampling(5)

      val MATRIX_SIZE = 16
      val matrixX = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(5))
      val matrixW = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(5))

      val expectedMatrixY = Array.ofDim[Long](MATRIX_SIZE, MATRIX_SIZE)
      for(m <- 0 until MATRIX_SIZE; n <- 0 until MATRIX_SIZE; k <- 0 until MATRIX_SIZE) {
        expectedMatrixY(m)(n) += (matrixX(m)(k) * matrixW(k)(n))
      }

      def writeMatrixToFile(filename: String, matrix: Array[Array[Int]]): Unit = {
        val writer = new PrintWriter(new File(filename))
        try {
          for (row <- matrix) {
            writer.println(row.mkString(" "))
          }
        } finally {
          writer.close() 
        }
      }

      println(s"--- Test $testIdx: Saving Test Matrices to Disk ---")
      writeMatrixToFile(s"simWorkspace/x_matrix_$testIdx.txt", matrixX)
      writeMatrixToFile(s"simWorkspace/w_matrix_$testIdx.txt", matrixW)
      

      val streamX = new Array[Int](64 * 64) // 64 beats * 64 values per beat
      val streamW = new Array[Int](64 * 64)
      var beat = 0

      for(m_t <- 0 until 4; n_t <- 0 until 4; k_t <- 0 until 4) {
        var elemIdx = 0
        // Extract the exact 4x4 tile from the full matrix row major
        for(i <- 0 until 4; j <- 0 until 4) {
          streamX(beat * 64 + elemIdx) = matrixX(m_t * 4 + i)(k_t * 4 + j)
          streamW(beat * 64 + elemIdx) = matrixW(k_t * 4 + i)(n_t * 4 + j)
          elemIdx += 1
        }
        beat += 1
      }

      def packTo512Bits(values: Array[Int], startIndex: Int): BigInt = {
        var packedWord: BigInt = 0
        for(i <- 0 until 64) {
          val shiftedValue = BigInt(values(startIndex + i)) << (i * 8)
          packedWord |= shiftedValue
        }
        packedWord
      }

      println("--- Signaling Start ---")
      dut.io.tile.loadStart #= true
      dut.clockDomain.waitSampling()
      dut.io.tile.loadStart #= false

      println("--- Streaming X and W into Buffers ---")
      
      for(b <- 0 until 64) {
        dut.io.tile.inputData.valid #= true
        dut.io.tile.inputData.payload #= packTo512Bits(streamX, b * 64)
        dut.clockDomain.waitSampling()
        while(!dut.io.tile.inputData.ready.toBoolean) { dut.clockDomain.waitSampling() } // Wait if hardware isn't ready
      }

      for(b <- 0 until 64) {
        dut.io.tile.inputData.valid #= true
        dut.io.tile.inputData.payload #= packTo512Bits(streamW, b * 64)
        dut.clockDomain.waitSampling()
        while(!dut.io.tile.inputData.ready.toBoolean) { dut.clockDomain.waitSampling() }
      }
      
      // Stop streaming
      dut.io.tile.inputData.valid #= false

      println("--- Waiting for Matrix Multiply to Finish ---")

      breakable { 
        while(!dut.io.tile.compEnd.toBoolean) {
          dut.clockDomain.waitSampling()
        }
      }

      val loadDebug = dut.dataStreamedToPE.toBoolean
      val readyDebug = dut.dataWasReady.toBoolean
      println(s"Data was streamed to PE: $loadDebug")
      println(s"Ready was triggered by DataFSM: $readyDebug")

      println("--- Validating Memory Y ---")
      
      var allMatched = true
      for (m_t <- 0 until 4; n_t <- 0 until 4) {
        val tileIdx = m_t * 4 + n_t
        val hwTileWord = dut.ppBuf.bufferY1.getBigInt(tileIdx) 
        
        var bitOffset = 0
        for(i <- 0 until 4; j <- 0 until 4) {
          val hwVal = (hwTileWord >> bitOffset) & BigInt("FFFFFFFF", 16)
          val swVal = expectedMatrixY(m_t * 4 + i)(n_t * 4 + j)
          
          if(hwVal != swVal) {
            println(s"MISMATCH at Matrix Coordinate (${m_t * 4 + i}, ${n_t * 4 + j}) -> HW: $hwVal, SW: $swVal")
            allMatched = false
          }
          bitOffset += 32
        }
      }

      if(allMatched) {
        println("SUCCESS! Hardware Matrix perfectly matches Software Matrix.")
        success += 1
      }
    }
    println(s"Succeeded $success out of $num_tests tests.")
  }
}