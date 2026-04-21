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


class TopLevel extends Component {

  val Params = new Params()

  val K_TILE = Params.K_TILE
  val N_TILE = Params.N_TILE
  val M_TILE = Params.M_TILE

  val NUM_PE = Params.NUM_PE

  val dataWidth = 512
  val bytesPerBeat = dataWidth / 8          // 64 Bytes
  val entries4KB = 4096 / bytesPerBeat 
  
  // Logic for write-back
  val packReg     = Reg(Bits(512 bits)) init(0)
  //val packCounter = Counter(dataWidth/32) // Pe output is 32 bits and we want to fit it into the dataWidth
  val writeAddress = Reg(UInt(log2Up(64) bits)) init(0)
  
  val io = new Bundle {
    val streamIn = slave Stream(Bits(512 bits))
    val startRun = in Bool()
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
    //val stream = out Vec()
  }

  io.writeDone := False
  io.reachedWait := False
  io.reachedLoad := False
  io.startAccumulate := False


  val bufferLoader = new PingPongBuffer()
  val tileTree = new TileTree(N_TILE=N_TILE, M_TILE=M_TILE, NUM_PE=NUM_PE)
  
  //val PE = new PE(inputWidth = 8, accumWidth = 32)
  var MATRIX_SIZE = 16 // number of elements in square matrix
  val cnt_N = Counter(MATRIX_SIZE / N_TILE)
  val cnt_K = Counter(MATRIX_SIZE / K_TILE) // THIS WILL BE ADDED TO CONFIG FILE!
  val cnt_M = Counter(MATRIX_SIZE / M_TILE)

  //cnt_buf counts which tile we're at along the buffer.
  val cnt_buf = Reg(UInt(log2Up(entries4KB) bits)) init(0) // should be in config file, equivalent to numTiles parameter in DATAFSM
  val local_cnt_buf = Reg(UInt(log2Up(entries4KB)+1 bits)) init(0)
  cnt_buf.simPublic()

  //val isFull = io.computeDone && packCounter.willOverflowIfInc 

  val bufferDrained = Bool()
  bufferDrained := local_cnt_buf === entries4KB

  bufferLoader.io.start := io.startRun
  bufferLoader.io.dataIn << io.streamIn 


  
  //io.x := Reg(Vec(Vec(UInt(32 bits), M_TILE), K_TILE))
  //io.w := Reg(Vec(Vec(UInt(32 bits), K_TILE), N_TILE))
  io.enable := False

  // initialize Array of processing Elements, in this case one PE per Tile
  
  // Signal to track when entire matmul is finished
  val matmulFinished = Bool()
  matmulFinished := cnt_K.willOverflowIfInc && cnt_N.willOverflowIfInc && cnt_M.willOverflowIfInc


  val accumulateDone = tileTree.io.accumulateDone


  val dataStreamedToPE = RegInit(False) //DEBUG
  dataStreamedToPE.simPublic()

  val dataWasReady = RegInit(False) // debug
  dataWasReady.simPublic()

  io.dataReady := bufferLoader.io.dataReady
  io.readTarget := bufferLoader.io.readTarget
  io.writeTarget := bufferLoader.io.writeTarget

  val writeData = packReg
  packReg.simPublic()

  val w_word = Bits(Params.K_TILE * Params.N_TILE * 8 bits)
  val x_word = Bits(Params.M_TILE * Params.K_TILE * 8 bits)

  //val writeEnableY1 = RegNext(isDraining && !io.writeTarget) init(False)
  //val writeEnableY2 = RegNext(isDraining && io.writeTarget) init(False)

  bufferLoader.io.writeAddressY := writeAddress
  bufferLoader.io.writeDataY    := packReg
  
  bufferLoader.io.readAddress := cnt_buf

  tileTree.io.startAccumulate := io.startAccumulate

  //x_word and w_word load a full tile EACH
  when(!io.readTarget) {
                w_word := bufferLoader.io.readDataW1
                x_word := bufferLoader.io.readDataX1
            } otherwise {
                w_word := bufferLoader.io.readDataW2
                x_word := bufferLoader.io.readDataX2
            }

  val x_flat = x_word.subdivideIn(8 bits).map(_.asUInt)
  val w_flat = w_word.subdivideIn(8 bits).map(_.asUInt)

  // assume row major packing (row 0 is elements 0-7, row 1 is 8-15, etc.)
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
  val peArray = new Array[PE](Params.NUM_PE)
  

  for (i <- 0 until Params.NUM_PE){
    val PE_i = new PE(inputWidth = 8, accumWidth = 32)
    PE_i.io.x_tile := x_tile
    PE_i.io.w_tile := w_tile
    PE_i.io.enable := io.enable
    PE_i.io.clear := io.startRun
    //PE_i.io.stream := stream(i)
    peArray(i) = PE_i
  }

  tileTree.io.tileOutputs := Vec(peArray.map(_.io.outputTile))

  val stream = Vec(peArray.map(_.io.stream))
  stream.foreach(_ := False)
  
  val currentPE = Counter(0 until Params.NUM_PE)
  //val 

  when(io.dataReady) {
    dataWasReady := True
  }

  // Collect all computeDone signals into vector
  val allcomputeDones = Vec(peArray.map(_.io.computeDone))
  val allReadDones = Vec(peArray.map(_.io.readDone))

  
  // This means all PE's finished
  val globalcomputeDone = allcomputeDones.asBits.andR
  val readDone = allReadDones.asBits.orR

  bufferLoader.io.readDone := globalcomputeDone

  io.finalSum := tileTree.io.finalSumTile


  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val LOADING = new State
    val WAIT_PE = new State
    val WAIT_ACCUM = new State
    val DRAIN_Y = new State
    val FLUSH_Y = new State
    val NEXT = new State
    val DONE = new State

    
    IDLE.whenIsActive {

        when(matmulFinished){
            goto(DONE)
        }
        .elsewhen(io.startRun){

            goto(LOADING)
        }
    }
    LOADING.whenIsActive{
        io.reachedLoad := True
        stream(currentPE) := True
    
        when(bufferDrained){
            cnt_buf := 0    
            goto(DRAIN_Y) 
        }
        .elsewhen(currentPE.willOverflowIfInc){
          cnt_buf := cnt_buf + 1
          goto(WAIT_PE)
        }
        .elsewhen(io.dataReady && cnt_buf === 0 || io.dataReady && readDone || cnt_buf > 0 && readDone){
          cnt_buf := cnt_buf + 1
          local_cnt_buf := local_cnt_buf + 1
          cnt_K.increment()

          currentPE.increment()
      
          goto(LOADING)
        }
    }

    WAIT_PE.whenIsActive{
        io.reachedWait := True
        io.enable := True
        
        // Wait for PEs to multiply
        when(globalcomputeDone){
            goto(WAIT_ACCUM)
        }
    }

    WAIT_ACCUM.whenIsActive{
        currentPE := 0
        io.startAccumulate := True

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
      // Wait for testbench/CPU to drop start signal before resetting to IDLE
      when(!io.startRun) {
        goto(IDLE)
      }
    }
  }
  // OLD VERSION: 
   /*  LOADING.whenIsActive{
        io.reachedLoad := True
        //for ( i<-0 until Params.NUM_PE){  
        
        stream(currentPE) := True
        when(bufferDrained){
            goto(DRAIN_Y)
        }
        .elsewhen(currentPE.willOverflowIfInc){
          // Increment cnt_K with every loaded tile
          goto(WAIT_PE)
        }
        .elsewhen(io.dataReady && cnt_buf === 0 || io.dataReady && readDone || cnt_buf > 0 && readDone){
          cnt_buf := cnt_buf + 1
          local_cnt_buf := local_cnt_buf + 1
          currentPE.increment()
           // this should be incremented by K_TILE and not just by 1!
          
          // When cnt_K is fully filled, increment cnt_N
          when(!matmulFinished){
            when(cnt_K.willOverflowIfInc){
              cnt_K.clear()
              when(cnt_N.willOverflowIfInc){
                cnt_N.clear()
                when(cnt_M.willOverflowIfInc){
                  cnt_M.clear()
                }
                .otherwise{
                  cnt_M.increment()
                }
              }
              .otherwise{
                cnt_N.increment()
              }
              
              // When cnt_N is fully filled, increment cnt_M
              
            }
            .otherwise{
              cnt_K.increment()
            }
          }
          goto(LOADING)
        }
        /*
        .elsewhen(globalcomputeDone && cnt_buf === entries4KB-1){
          local_cnt_buf := local_cnt_buf + 1
          goto(WAIT_PE)
        }
        .elsewhen(globalcomputeDone || cnt_buf > 0){
            dataStreamedToPE := True

            //cnt_buf := cnt_buf + 1
            //local_cnt_buf := local_cnt_buf + 1

            goto(WAIT_PE)
         }*/
    }

    WAIT_PE.whenIsActive{
        io.reachedWait := True
        // Consider pre-fetch here
        io.enable := True
        when(globalcomputeDone){
            // tigger accumulator, wait for accumulator then go back to loading weights
            goto(WAIT_ACCUM)
        }
    }

    WAIT_ACCUM.whenIsActive{
        currentPE:=0
        io.startAccumulate := True

        when(accumulateDone){
          goto(LOADING)
        }

    }

    DRAIN_Y.whenIsActive{
        cnt_buf := 0    
        // write output Tile to Y
    
        // write output Tile to Y
        packReg := io.finalSum.asBits 
        

        //packCounter.increment()
        goto(IDLE)
        // question: go back to idle, write back value to hbm/global buffer AND then wait for start signal again?
        
    }
    DONE.whenIsActive{
      io.writeDone := True
    }
  } */
  val isDraining = fsm.isActive(fsm.DRAIN_Y)
  tileTree.io.clear := isDraining
  
  val writeEnableY1 = RegNext(isDraining && !io.readTarget) init(False) // reg next to ensure we dont write back junk data
  val writeEnableY2 = RegNext(isDraining && io.readTarget) init(False) // we should add a signal for when writeback is done

  bufferLoader.io.writeEnableY1 := writeEnableY1
  bufferLoader.io.writeEnableY2 := writeEnableY2
  bufferLoader.bufferY1.simPublic()
  bufferLoader.bufferY2.simPublic()

  when(writeEnableY1 || writeEnableY2) {
          writeAddress := writeAddress + 1
      }
}

object TopLevelTestbench extends App {
  
  SimConfig.withWave.compile(new TopLevel).doSim { dut =>
    
    val num_tests = 1
    var success = 0
    
    dut.clockDomain.forkStimulus(period = 10)
    
    for(testIdx <- 0 until num_tests){
      
      dut.io.startRun #= false
      dut.io.streamIn.valid #= false
      dut.io.streamIn.payload #= 0
      dut.clockDomain.waitSampling(5)

      // 1. Define full 16x16 Matrices (which perfectly break into 4x4 grid of 4x4 tiles)
      val MATRIX_SIZE = 16
      val matrixX = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(5))
      val matrixW = Array.fill(MATRIX_SIZE, MATRIX_SIZE)(Random.nextInt(5))

      // 2. Software Reference Calculation (True Matrix Multiplication)
      val expectedMatrixY = Array.ofDim[Long](MATRIX_SIZE, MATRIX_SIZE)
      for(m <- 0 until MATRIX_SIZE; n <- 0 until MATRIX_SIZE; k <- 0 until MATRIX_SIZE) {
        expectedMatrixY(m)(n) += (matrixX(m)(k) * matrixW(k)(n))
      }

      // Helper to write matrices to file for human readability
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
      
      // 3. Flatten and Tile the data for the 512-bit Hardware Stream
      // The FSM loops K fastest, then N, then M. We must stream tiles in this exact order.
      // 4 tiles * 4 tiles * 4 tiles = 64 tile operations total.
      val streamX = new Array[Int](64 * 64) // 64 beats * 64 values per beat
      val streamW = new Array[Int](64 * 64)
      var beat = 0

      for(m_t <- 0 until 4; n_t <- 0 until 4; k_t <- 0 until 4) {
        var elemIdx = 0
        // Extract the exact 4x4 tile from the full matrix (Row-major packing)
        for(i <- 0 until 4; j <- 0 until 4) {
          streamX(beat * 64 + elemIdx) = matrixX(m_t * 4 + i)(k_t * 4 + j)
          streamW(beat * 64 + elemIdx) = matrixW(k_t * 4 + i)(n_t * 4 + j)
          elemIdx += 1
        }
        // The remaining 48 indices for this beat are left as 0 (implicit padding)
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
      dut.io.startRun #= true
      dut.clockDomain.waitSampling()
      dut.io.startRun #= false

      println("--- Streaming X and W into Buffers ---")
      
      // Stream exactly 64 beats of X
      for(b <- 0 until 64) {
        dut.io.streamIn.valid #= true
        dut.io.streamIn.payload #= packTo512Bits(streamX, b * 64)
        dut.clockDomain.waitSampling()
        while(!dut.io.streamIn.ready.toBoolean) { dut.clockDomain.waitSampling() } // Wait if hardware isn't ready
      }

      // Stream exactly 64 beats of W
      for(b <- 0 until 64) {
        dut.io.streamIn.valid #= true
        dut.io.streamIn.payload #= packTo512Bits(streamW, b * 64)
        dut.clockDomain.waitSampling()
        while(!dut.io.streamIn.ready.toBoolean) { dut.clockDomain.waitSampling() }
      }
      
      // Stop streaming
      dut.io.streamIn.valid #= false

      println("--- Waiting for Matrix Multiply to Finish ---")

      breakable { 
        while(!dut.io.writeDone.toBoolean) {
          dut.clockDomain.waitSampling()
        }
      }

      val loadDebug = dut.dataStreamedToPE.toBoolean
      val readyDebug = dut.dataWasReady.toBoolean
      println(s"Data was streamed to PE: $loadDebug")
      println(s"Ready was triggered by DataFSM: $readyDebug")

      println("--- Validating Memory Y ---")
      
      var allMatched = true
      // The hardware calculated 16 output tiles (4x4 grid of tiles).
      for (m_t <- 0 until 4; n_t <- 0 until 4) {
        val tileIdx = m_t * 4 + n_t
        // Fetch the 512-bit word from the hardware RAM
        val hwTileWord = dut.bufferLoader.bufferY1.getBigInt(tileIdx)
        
        // Unpack the sixteen 32-bit sums from the 512-bit word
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