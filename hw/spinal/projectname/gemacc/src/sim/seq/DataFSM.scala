package gemacc.src.sim.seq

// Contains a simulation of the DataFSM module as well as a testbench class 

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._

class MinimalBufferLoader extends Component {
  // Config
  // We only load 4KB for testing purposes
  val dataWidth = 512
  val bytesPerBeat = dataWidth / 8          // 64 Bytes
  val entries4KB = 4096 / bytesPerBeat      // 64 Entries to reach 4 KB

  // IO Definition
  val io = new Bundle {
    val dataIn = slave Stream(Bits(dataWidth bits)) // Simple streaming input
    val start  = in Bool()
    val readDone = in Bool()
    val done   = out Bool()
    val waitReached = out Bool() // Debug signal to check if we reach wait_buf state successfully
    val waitExited = out Bool() // Debug signal to check if we exited wait_buf state successfully
    val dataReady = out Bool()
    val readTarget = out Bool() 
    val writeTarget = out Bool()
    val readDataW1 = out Bits(512 bits)
    val readDataX1 = out Bits(512 bits)
    val readDataW2 = out Bits(512 bits)
    val readDataX2 = out Bits(512 bits)
    val readAddress = in UInt(6 bits)
    val writeAddressY = in UInt(6 bits)
    val writeDataY    = in Bits(512 bits)
    val writeEnableY1 = in Bool()
    val writeEnableY2 = in Bool()
  }

  // Instantiate ping and pong buffers
  val bufferX1 = Mem(Bits(dataWidth bits), wordCount = entries4KB).simPublic()
  val bufferW1 = Mem(Bits(dataWidth bits), wordCount = entries4KB).simPublic()
  val bufferY1 = Mem(Bits(dataWidth bits), wordCount = entries4KB).simPublic()

  val bufferX2 = Mem(Bits(dataWidth bits), wordCount = entries4KB).simPublic()
  val bufferW2 = Mem(Bits(dataWidth bits), wordCount = entries4KB).simPublic()
  val bufferY2 = Mem(Bits(dataWidth bits), wordCount = entries4KB).simPublic()

  bufferY1.write(address = io.writeAddressY, data = io.writeDataY, enable = io.writeEnableY1)
  bufferY2.write(address = io.writeAddressY, data = io.writeDataY, enable = io.writeEnableY2)


  // Default Signal Values
  io.dataIn.ready := False
  io.done := False
  io.waitReached := False
  io.waitExited := False
  //io.writeAddressY := False
  
   
    
  //val writeEnableY1 = in Bool()
  //val writeEnableY2 = in Bool()

  val writeAddress = Reg(UInt(log2Up(entries4KB) bits)) init(0)

  val writeEnableX1 = False
  val writeEnableW1 = False
  val writeEnableY1 = False

  val writeEnableX2 = False
  val writeEnableW2 = False
  val writeEnableY2 = False

  // Internal control signals/registers. These keep track of whether a buffer is already filled.
  val dataReady1 = RegInit(False)
  val dataReady2 = RegInit(False)
  io.dataReady :=  dataReady1 || dataReady2

  //io.readTarget := RegInit(False) // False := Buffer 1, True := Buffer 2
  //io.writeTarget := RegInit(False)

  val readTargetReg  = RegInit(False)
  val writeTargetReg = RegInit(False)

  io.readTarget  := readTargetReg
  io.writeTarget := writeTargetReg
  
  val bufferAvailable = Bool() 
  bufferAvailable := (!io.writeTarget && !dataReady1) || (io.writeTarget && !dataReady2) // buffer we want to write to is not full  

  // Connect memory write ports to our signals
  bufferX1.write(address = writeAddress, data = io.dataIn.payload, enable = writeEnableX1)
  bufferW1.write(address = writeAddress, data = io.dataIn.payload, enable = writeEnableW1)
  //bufferY1.write(address = writeAddress, data = io.dataIn.payload, enable = writeEnableY1)

  bufferX2.write(address = writeAddress, data = io.dataIn.payload, enable = writeEnableX2)
  bufferW2.write(address = writeAddress, data = io.dataIn.payload, enable = writeEnableW2)
  //bufferY2.write(address = writeAddress, data = io.dataIn.payload, enable = writeEnableY2)


// global signal 
  when(io.readDone) {
    when(!io.readTarget) { 
      dataReady1 := False
    } otherwise {
      dataReady2 := False
    }
    // Flip the read pointer to the other buffer
    // readTargetReg := !readTargetReg enable once PE actually goes through full buffer
  }

  // FSM
  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val WORKING = new State
    val WAIT_BUF = new State
    val LOAD_X = new State
    val LOAD_W = new State
    val LOAD_Y = new State
    val DONE   = new State

    // counter that automatically resets at 64
    val beatCounter = Counter(entries4KB)

    IDLE.whenIsActive {
      beatCounter.clear()
      writeAddress:=0

      when(io.start) {
        goto(WORKING)
      }
    }

    WORKING.whenIsActive {
     
      when(bufferAvailable) {
        goto(LOAD_X)
      } otherwise{
        goto(WAIT_BUF)

      }
    }

    WAIT_BUF.whenIsActive{
      io.waitReached := True
      when(io.readDone){
        // other buffer is available for use now, and we may fill the previously used one!
        goto(LOAD_X)
      }
    }

    LOAD_X.whenIsActive {
      io.dataIn.ready := True 
      io.waitExited := True
      when(io.dataIn.fire) {  // "fire" means valid and ready are both True
        when(!io.writeTarget) {
        writeEnableX1 := True  
        } otherwise {
        writeEnableX2 := True 
        }
        writeAddress := writeAddress + 1
        beatCounter.increment()
        
        when(beatCounter.willOverflowIfInc) { // If we just hit 64 beats (4 KB)
          writeAddress := 0
          goto(LOAD_W)
        }
      }
    }

    LOAD_W.whenIsActive {
      io.dataIn.ready := True
      when(io.dataIn.fire) {
        when(!io.writeTarget) {
        writeEnableW1 := True  
        } otherwise {
        writeEnableW2 := True 
        }
        writeAddress := writeAddress + 1
        beatCounter.increment()
        
        when(beatCounter.willOverflowIfInc) {
          writeAddress := 0
          //goto(LOAD_Y)
          goto(DONE)
        }
      }
    }
/* 
    LOAD_Y.whenIsActive {
      io.dataIn.ready := True
      when(io.dataIn.fire) {
        when(!writeTarget) {
        writeEnableY1 := True  
        } otherwise {
        writeEnableY2 := True 
        }
        writeAddress := writeAddress + 1
        beatCounter.increment()
        
        when(beatCounter.willOverflowIfInc) {
          writeAddress := 0
          goto(DONE)
        }
      }
    } */
    DONE.onEntry {
      when(!io.writeTarget) {
        dataReady1 := True
      } otherwise {
        dataReady2 := True
      }
      
     writeTargetReg := !writeTargetReg
    }

    DONE.whenIsActive {
      io.done := True
      
      when(!io.start) { // Wait for the start signal to go low before resetting
        goto(IDLE)
      }
    }
  }
  io.readDataW1 := bufferW1.readAsync(io.readAddress)
  io.readDataX1 := bufferX1.readAsync(io.readAddress)
  io.readDataW2 := bufferW2.readAsync(io.readAddress)
  io.readDataX2 := bufferX2.readAsync(io.readAddress)
}

object BufferLoaderTestbench extends App {

  SimConfig.withWave.compile(new MinimalBufferLoader).doSim { dut =>
    
    dut.clockDomain.forkStimulus(period = 10) // 10 units of time per clock cycle
    dut.io.readDone #= false

    dut.io.start #= false          
    dut.io.dataIn.valid #= false
    dut.io.dataIn.payload #= 0
    
    // Wait for a few clock cycles 
    dut.clockDomain.waitSampling(5) 

    // Signal start for exactly one clock cycle
    println("--- Signaling Start ---")
    dut.io.start #= true
    dut.clockDomain.waitSampling()
    dut.io.start #= false

    // Feed 192 beats of data (64 for X, 64 for W, 64 for Y) then do it again for 2nd buffer
    var testValue = 1 // We will send 1, 2, 3, 4... for simplicity
    var beatsSent = 0

    println("--- Streaming Data ---")
    while(beatsSent < 192) {
      dut.io.dataIn.valid #= true
      dut.io.dataIn.payload #= testValue

      // Tick the clock forward one cycle
      dut.clockDomain.waitSampling()

      if(dut.io.dataIn.ready.toBoolean) {
        beatsSent += 1
        testValue += 1 // Increment the data for the next beat
      }
    }

    // Stop sending data
    dut.io.dataIn.valid #= false

    println("--- Waiting for Hardware to Finish ---")
    while(!dut.io.done.toBoolean) {
      dut.clockDomain.waitSampling()
    }
    println("--- DONE Flag Received! ---\n")
    // Fill 2nd buffer too
    beatsSent = 0
    println("--- Signaling Start Again ---")
    dut.io.start #= true
    dut.clockDomain.waitSampling()
    dut.io.start #= false


    println("--- Streaming Data ---")
    while(beatsSent < 192) {
      dut.io.dataIn.valid #= true
      dut.io.dataIn.payload #= testValue

      // Tick the clock forward one cycle
      dut.clockDomain.waitSampling()

      if(dut.io.dataIn.ready.toBoolean) {
        beatsSent += 1
        testValue += 1 // Increment the data for the next beat
      }
    }

    dut.io.dataIn.valid #= false

    println("--- Waiting for Hardware to Finish ---")
    while(!dut.io.done.toBoolean) {
      dut.clockDomain.waitSampling()
    }
    println("--- DONE Flag Received! ---\n")

    println("--- Signaling Start Again ---")
    dut.io.start #= true
    dut.clockDomain.waitSampling()
    dut.io.start #= false

    while(!dut.io.waitReached.toBoolean) {
      dut.clockDomain.waitSampling()
      if(dut.io.waitExited.toBoolean){
        println("--- Error: Did not enter Wait_BUF ---")
        throw new RuntimeException("--- Error: Did not enter Wait_BUF ---")
      }
    }
    println("--- Reached Wait_BUF State ---")
    dut.clockDomain.waitSampling()

    println("--- Attempting to exit Wait_BUF State ---")

    dut.io.readDone #= true
    dut.clockDomain.waitSampling()
    dut.io.readDone #= false

    while(!dut.io.waitExited.toBoolean) {
      dut.clockDomain.waitSampling()
    }

    println("first and last values of each buffer:")
    
    println(s"BufferX1[0]  = ${dut.bufferX1.getBigInt(0)}")  // 1
    println(s"BufferX1[63] = ${dut.bufferX1.getBigInt(63)}") // 64
    
    println(s"BufferW1[0]  = ${dut.bufferW1.getBigInt(0)}")  // 65
    println(s"BufferW1[63] = ${dut.bufferW1.getBigInt(63)}") // 128
    
    println(s"BufferY1[0]  = ${dut.bufferY1.getBigInt(0)}")  // 129
    println(s"BufferY1[63] = ${dut.bufferY1.getBigInt(63)}") // 192

    println(s"BufferX2[0]  = ${dut.bufferX2.getBigInt(0)}")  // 193
    println(s"BufferX2[63] = ${dut.bufferX2.getBigInt(63)}") // 256
    
    println(s"BufferW2[0]  = ${dut.bufferW2.getBigInt(0)}")  // 257
    println(s"BufferW2[63] = ${dut.bufferW2.getBigInt(63)}") // 320
    
    println(s"BufferY2[0]  = ${dut.bufferY2.getBigInt(0)}")  // 321
    println(s"BufferY2[63] = ${dut.bufferY2.getBigInt(63)}") // 384
  }
}