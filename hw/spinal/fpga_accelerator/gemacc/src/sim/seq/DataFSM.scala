package gemacc.src.sim.seq

import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import gemacc.src.sim.seq.Params


class PingPongBuffer(conf: SystemConfig) extends Component {
  
  // 1. Import your tile dimensions
  val M_TILE = conf.M_TILE
  val K_TILE = conf.K_TILE
  val N_TILE = conf.N_TILE

  
  val xTileWidth = conf.X_TILE_SIZE
  val wTileWidth = conf.W_TILE_SIZE
  val yTileWidth = M_TILE * N_TILE * 32 //(Params.XdataBits + Params.WdataBits + log2Up(Params.K)+Params.guardBits)
// 32 bit accumulator width to protect from overflows
  val streamWidth = conf.streamWidth 
  val numTiles = conf.NUM_TILES 

  val io = new Bundle {
    val dataIn = slave Stream(Bits(conf.X_TILE_SIZE bits)) // again, this only works if tiles are the same size.
    val start  = in Bool()
    val readDone = in Bool()
    val done   = out Bool()
    val waitReached = out Bool() 
    val waitExited = out Bool() 
    val dataReady = out Bool()
    val readTarget = out Bool() 
    val writeTarget = out Bool()
    
    val readDataX1 = out Bits(xTileWidth bits)
    val readDataW1 = out Bits(wTileWidth bits)
    val readDataX2 = out Bits(xTileWidth bits)
    val readDataW2 = out Bits(wTileWidth bits)
    
    val readAddress = in UInt(log2Up(numTiles) bits)
    val writeAddressY = in UInt(log2Up(conf.NUM_TILES_Y) bits)
    
    val writeDataY    = in Bits(yTileWidth bits)
    val writeEnableY1 = in Bool()
    val writeEnableY2 = in Bool()
  }

  val bufferX1 = Mem(Bits(xTileWidth bits), wordCount = numTiles)
  val bufferW1 = Mem(Bits(wTileWidth bits), wordCount = numTiles)
  val bufferY1 = Mem(Bits(yTileWidth bits), wordCount = conf.NUM_TILES_Y)

  val bufferX2 = Mem(Bits(xTileWidth bits), wordCount = numTiles)
  val bufferW2 = Mem(Bits(wTileWidth bits), wordCount = numTiles)
  val bufferY2 = Mem(Bits(yTileWidth bits), wordCount = conf.NUM_TILES_Y)

  bufferY1.write(address = io.writeAddressY, data = io.writeDataY, enable = io.writeEnableY1)
  bufferY2.write(address = io.writeAddressY, data = io.writeDataY, enable = io.writeEnableY2)

  // Default Signal Values
  io.dataIn.ready := False
  io.done := False
  io.waitReached := False
  io.waitExited := False

  val writeAddress = Reg(UInt(log2Up(numTiles) bits)) init(0)

  val writeEnableX1 = False
  val writeEnableW1 = False

  val writeEnableX2 = False
  val writeEnableW2 = False

  val dataReady1 = RegInit(False)
  val dataReady2 = RegInit(False)
  io.dataReady :=  dataReady1 || dataReady2

  val readTargetReg  = RegInit(False)
  val writeTargetReg = RegInit(False)

  io.readTarget  := readTargetReg
  io.writeTarget := writeTargetReg
  
  val bufferAvailable = (!io.writeTarget && !dataReady1) || (io.writeTarget && !dataReady2)

  val slicedXData = io.dataIn.payload.resize(xTileWidth)
  val slicedWData = io.dataIn.payload.resize(wTileWidth)

  bufferX1.write(address = writeAddress, data = slicedXData, enable = writeEnableX1)
  bufferW1.write(address = writeAddress, data = slicedWData, enable = writeEnableW1)

  bufferX2.write(address = writeAddress, data = slicedXData, enable = writeEnableX2)
  bufferW2.write(address = writeAddress, data = slicedWData, enable = writeEnableW2)

  when(io.readDone) {
    when(!io.readTarget) { 
      dataReady1 := False
    } .otherwise {
      dataReady2 := False
    }
  }

  // FSM
  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val WORKING = new State
    val WAIT_BUF = new State
    val LOAD_X = new State
    val LOAD_W = new State
    val DONE   = new State

    val beatCounter = Counter(numTiles)

    IDLE.whenIsActive {
      beatCounter.clear()
      writeAddress := 0
      when(io.start) { goto(WORKING) }
    }

    WORKING.whenIsActive {
      when(bufferAvailable) { goto(LOAD_X) } 
      .otherwise { goto(WAIT_BUF) }
    }

    WAIT_BUF.whenIsActive{
      io.waitReached := True
      when(io.readDone){ goto(LOAD_X) }
    }

    LOAD_X.whenIsActive {
      io.dataIn.ready := True 
      io.waitExited := True
      when(io.dataIn.fire) {  
        when(!io.writeTarget) { writeEnableX1 := True } 
        .otherwise { writeEnableX2 := True }
        
        writeAddress := writeAddress + 1
        beatCounter.increment()
        
        when(beatCounter.willOverflowIfInc) { 
          writeAddress := 0
          goto(LOAD_W)
        }
      }
    }

    LOAD_W.whenIsActive {
      io.dataIn.ready := True
      when(io.dataIn.fire) {
        when(!io.writeTarget) { writeEnableW1 := True } 
        .otherwise { writeEnableW2 := True }
        
        writeAddress := writeAddress + 1
        beatCounter.increment()
        
        when(beatCounter.willOverflowIfInc) {
          writeAddress := 0
          goto(DONE)
        }
      }
    }

    DONE.onEntry {
      when(!io.writeTarget) { dataReady1 := True } 
      .otherwise { dataReady2 := True }
      writeTargetReg := !writeTargetReg
    }

    DONE.whenIsActive {
      io.done := True
      when(!io.start) { goto(IDLE) }
    }
  }
  
  io.readDataX1 := bufferX1.readAsync(io.readAddress)
  io.readDataW1 := bufferW1.readAsync(io.readAddress)
  io.readDataX2 := bufferX2.readAsync(io.readAddress)
  io.readDataW2 := bufferW2.readAsync(io.readAddress)
}

/* object BufferLoaderTestbench extends App {

  SimConfig.withWave.compile(new PingPongBuffer).doSim { dut =>
    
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
} */