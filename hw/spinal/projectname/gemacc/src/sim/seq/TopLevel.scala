package gemacc.src.sim.seq
import gemacc.src.sim.seq.MinimalBufferLoader
import gemacc.src.sim.seq.PE

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._
import scala.util.control.Breaks._
import scala.util.Random
import java.io.PrintWriter
import java.io.File


class TopLevel extends Component {

  val dataWidth = 512
  val bytesPerBeat = dataWidth / 8          // 64 Bytes
  val entries4KB = 4096 / bytesPerBeat 
  
  // Logic for write-back
  val packReg     = Reg(Bits(512 bits)) init(0)
  val packCounter = Counter(dataWidth/32) // Pe output is 32 bits and we want to fit it into the dataWidth
  val writeAddress = Reg(UInt(6 bits)) init(0)
  
  val io = new Bundle {
    val streamIn = slave Stream(Bits(512 bits))
    val startRun = in Bool()
    val dataReady = out Bool()
    val readTarget = out Bool()
    val writeTarget = out Bool()
    val readDone = out Bool()
    val finalSum = out UInt(32 bits) 
    val x = out UInt(8 bits)
    val w = out UInt(8 bits)
    val enable = out Bool()
    val writeDone = out Bool()
    val reachedWait = out Bool()
    val reachedLoad = out Bool()
    val stream = out Bool()
  }

  io.writeDone := False
  io.reachedWait := False
  io.reachedLoad := False
  io.stream := False

  val bufferLoader = new MinimalBufferLoader()
  val PE = new PE(inputWidth = 8, accumWidth = 32)

  //val cnt_N = Counter(N)
  //val cnt_K = Counter(N)
  //val cnt_M = Counter(N)
  val cnt_buf = Reg(UInt(log2Up(entries4KB) bits)) init(0)
  val local_cnt_buf = Reg(UInt(log2Up(entries4KB)+1 bits)) init(0)
  cnt_buf.simPublic()

  val isFull = io.readDone && packCounter.willOverflowIfInc 

  val bufferDrained = Bool()
  bufferDrained := local_cnt_buf === entries4KB

  bufferLoader.io.start := io.startRun
  bufferLoader.io.dataIn << io.streamIn 

  val writeEnableY1 = RegNext(isFull && !io.writeTarget) init(False)
  val writeEnableY2 = RegNext(isFull && io.writeTarget) init(False)
  

  // in the future consider a seperate write-back module for increased parallelism
  io.x := 0
  io.w := 0
  io.enable := False
  PE.io.x := io.x
  PE.io.w := io.w
  PE.io.enable := io.enable
  PE.io.clear := io.startRun
  PE.io.stream := io.stream

  val dataStreamedToPE = RegInit(False) //DEBUG
  dataStreamedToPE.simPublic()

  val dataWasReady = RegInit(False) // debug
  dataWasReady.simPublic()

  io.finalSum := PE.io.outSum
  io.dataReady := bufferLoader.io.dataReady
  io.readTarget := bufferLoader.io.readTarget
  io.writeTarget := bufferLoader.io.writeTarget
  io.readDone := PE.io.readDone

  val writeData = packReg
  packReg.simPublic()

  val w_word = Bits(512 bits)
  val x_word = Bits(512 bits) 

  bufferLoader.io.writeAddressY := writeAddress
  bufferLoader.io.writeDataY    := packReg
  bufferLoader.io.writeEnableY1 := writeEnableY1
  bufferLoader.io.writeEnableY2 := writeEnableY2
  bufferLoader.io.readAddress := cnt_buf
  bufferLoader.io.readDone := PE.io.readDone


  when(writeEnableY1 || writeEnableY2) {
            writeAddress := writeAddress + 1
        }

  when(!io.readTarget) {
                w_word := bufferLoader.io.readDataW1
                x_word := bufferLoader.io.readDataX1
            } otherwise {
                w_word := bufferLoader.io.readDataW2
                x_word := bufferLoader.io.readDataX2
            }
  when(io.dataReady) {
    dataWasReady := True
  }

  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val LOADING = new State
    val WAIT_PE = new State
    val DRAIN_Y = new State
    val NEXT = new State
    val DONE = new State

    
    IDLE.whenIsActive {
        when(io.startRun){

            goto(LOADING)
        }
    }
    
    LOADING.whenIsActive{
        io.reachedLoad := True
        
        io.w := w_word(7 downto 0).asUInt
        io.x := x_word(7 downto 0).asUInt

        io.stream := True
        when(bufferDrained){
            goto(DRAIN_Y)
        }
        .elsewhen(io.dataReady && cnt_buf === entries4KB-1){
          local_cnt_buf := local_cnt_buf + 1
          goto(WAIT_PE)
        }
        .elsewhen(io.dataReady || cnt_buf > 0){
            dataStreamedToPE := True

            cnt_buf := cnt_buf + 1
            local_cnt_buf := local_cnt_buf + 1

            goto(WAIT_PE)
        }
    }

    WAIT_PE.whenIsActive{
        io.reachedWait := True
        // Consider pre-fetch here
        io.enable := True
        when(io.readDone){

            goto(LOADING)
        }
    }

    DRAIN_Y.whenIsActive{
        cnt_buf := 0
    
     
        packReg := io.finalSum.asBits ## packReg(511 downto 32) 
        packCounter.increment()

        goto(DONE)
    }
    DONE.whenIsActive{
      io.writeDone := True

    }
  }
}

object TopLevelTestbench extends App {
  
  SimConfig.withWave.compile(new TopLevel).doSim { dut =>
    
    val num_tests = 10
    var success = 0
    
    for(i <- 0 until num_tests){
    
      dut.clockDomain.forkStimulus(period = 10)

      
      dut.io.startRun #= false
      dut.io.streamIn.valid #= false
      dut.io.streamIn.payload #= 0
      dut.clockDomain.waitSampling(5)


      val xValues = Array.fill(4096)(Random.nextInt(5))
      val wValues = Array.fill(4096)(Random.nextInt(5))

      def writeArrayToFile(filename: String, data: Array[Int], valuesPerLine: Int = 64): Unit = {
        val writer = new PrintWriter(new File(filename))
        try {
          for (i <- data.indices) {
            writer.print(s"${data(i)} ")
            if ((i + 1) % valuesPerLine == 0) {
              writer.println()
            }
          }
        } finally {
          writer.close() 
        }
      }

      println("--- Saving Test Vectors to Disk ---")
      writeArrayToFile("simWorkspace/x_test_vectors.txt", xValues)
      writeArrayToFile("simWorkspace/w_test_vectors.txt", wValues)
      println("--- Files Saved Successfully ---")
      
      

      var expectedDotProduct: Long = 0
      for(i <- 0 until 64) {
        expectedDotProduct += (xValues(64*i) * wValues(64*i))
      }
      println(s"TESTBENCH CALCULATION: Expected Dot Product = $expectedDotProduct")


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
      
      // Stream X
      for(beat <- 0 until 64) {
        dut.io.streamIn.valid #= true
        dut.io.streamIn.payload #= packTo512Bits(xValues, beat * 64)
        dut.clockDomain.waitSampling()
        while(!dut.io.streamIn.ready.toBoolean) { dut.clockDomain.waitSampling() } // Wait if hardware isn't ready
      }

      // Stream W
      for(beat <- 0 until 64) {
        dut.io.streamIn.valid #= true
        dut.io.streamIn.payload #= packTo512Bits(wValues, beat * 64)
        dut.clockDomain.waitSampling()
        while(!dut.io.streamIn.ready.toBoolean) { dut.clockDomain.waitSampling() }
      }
      
      // Stop streaming
      dut.io.streamIn.valid #= false

      for(i <- 0 until 64){
        
      }

      println("--- Waiting for Compute and Write-Back ---")

      breakable { while(!dut.io.writeDone.toBoolean) {
        dut.clockDomain.waitSampling()
        /* val cntDebug = dut.cnt_buf.toInt
        if(dut.io.reachedWait.toBoolean){
          println("Stuck in Wait")
          println(s"Cnt_buf was $cntDebug")
          break  
        }
        else if(dut.io.reachedLoad.toBoolean){
          println("Stuck in Load.")
          println(s"Cnt_buf was $cntDebug")
          break 
        } */
      }
    }
      val loadDebug = dut.dataStreamedToPE.toBoolean
      val readyDebug = dut.dataWasReady.toBoolean

      println(s"Data was streamed to PE: $loadDebug")

      println(s"Ready was triggered by DataFSM: $readyDebug")
      println("--- Validating Memory Y ---")
      
      val hardwareResult = dut.PE.io.outSum.toBigInt
      
      println(s"HARDWARE CALCULATION: $hardwareResult")

      if(hardwareResult == expectedDotProduct) {
        println("SUCCESS")
        success += 1
      } else {
        println("MISMATCH")
      }
    }
    println(s"Succeeded $success out of $num_tests tests.")
  }
}