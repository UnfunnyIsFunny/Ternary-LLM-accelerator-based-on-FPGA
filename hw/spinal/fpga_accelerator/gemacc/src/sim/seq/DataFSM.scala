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
  val yTileWidth = M_TILE * N_TILE * conf.YdataBits //(Params.XdataBits + Params.WdataBits + log2Up(Params.K)+Params.guardBits)
// 32 bit accumulator width to protect from overflows
  val streamWidth = conf.streamWidth 
  val numTiles = conf.NUM_TILES 

  val io = new Bundle {
    val dataIn = slave Stream(Bits(conf.X_TILE_SIZE bits)) // again, this only works if tiles are the same size.
    val start  = in Bool()
    //val readDone = in Bool()
    val done   = out Bool()
    //val dataReady = out Bool()
    val readTarget = out Bool() 
    val dataReady = out Bool()
    val writeTarget = out Bool()
    val readDone      = in Bool()
    val readDataX1 = out Bits(xTileWidth bits)
    val readDataW1 = out Bits(wTileWidth bits)
    val readDataX2 = out Bits(xTileWidth bits)
    val readDataW2 = out Bits(wTileWidth bits)
    val readDataY1 = out Bits(yTileWidth bits)
    val readDataY2 = out Bits(yTileWidth bits)
    val writeAddress = in UInt(log2Up(numTiles) bits) 
    val readAddress = in UInt(log2Up(numTiles) bits)
    val dataType      = in UInt(conf.ROW_TILE_WIDTH bits)
    val readAddressY = in UInt(log2Up(conf.NUM_TILES_Y) bits)
    val writeAddressY = in UInt(log2Up(conf.NUM_TILES_Y) bits)
    //val dataType = in UInt(conf.ROW_TILE_WIDTH bits)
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

  bufferY1.write(address = io.writeAddressY.resized, data = io.writeDataY, enable = io.writeEnableY1)
  bufferY2.write(address = io.writeAddressY.resized, data = io.writeDataY, enable = io.writeEnableY2)

  // Default Signal Values
  io.dataIn.ready := False
  io.done := False

  val readAddress = io.readAddress % numTiles


  val readAddressY = io.writeAddress % conf.NUM_TILES_Y

  //  val writeAddressY = io.writeAddress % conf.NUM_TILES_Y

  val writeEnableX1 = False
  val writeEnableW1 = False

  val writeEnableX2 = False
  val writeEnableW2 = False

  val readTargetReg  = RegInit(False)
  val writeTargetReg = RegInit(False)
  
  // signal to top level that data is ready!
  io.readTarget  := readTargetReg
  io.writeTarget := writeTargetReg
  
  //val bufferAvailable = (!io.writeTarget && !dataReady1) || (io.writeTarget && !dataReady2)

  val slicedXData = io.dataIn.payload.resize(xTileWidth)
  val slicedWData = io.dataIn.payload.resize(wTileWidth)

  bufferX1.write(address = (io.writeAddress % numTiles).resized, data = slicedXData, enable = writeEnableX1)
  bufferW1.write(address = (io.writeAddress % numTiles).resized, data = slicedWData, enable = writeEnableW1)
  bufferX2.write(address = (io.writeAddress % numTiles).resized, data = slicedXData, enable = writeEnableX2)
  bufferW2.write(address = (io.writeAddress % numTiles).resized, data = slicedWData, enable = writeEnableW2)
  // when(io.readDone) {
  //   when(!io.readTarget) { 
  //     dataReady1 := False
  //   } .otherwise {
  //     dataReady2 := False
  //   }
  // }

   when(io.readDone && readAddress === numTiles -1){
    readTargetReg := !readTargetReg
   }

  // FSM
  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val WORKING = new State
    //val WAIT_BUF = new State
    val LOAD = new State
    val DONE   = new State

    val beatCounter = Counter(numTiles)

    IDLE.whenIsActive {
      when(io.start) { goto(WORKING) }
    }

    WORKING.whenIsActive {
      //when(bufferAvailable) {
      goto(LOAD)
      //} 
    }

    LOAD.whenIsActive {
      io.dataIn.ready := True 
      when(io.dataIn.fire) {  
        switch(io.dataType) {
          is(conf.W){
            when(!io.writeTarget) { writeEnableW1 := True } 
            .otherwise { writeEnableW2 := True }
            //beatCounter.increment()
          }
          is(conf.X){
            when(!io.writeTarget) { writeEnableX1 := True } 
            .otherwise { writeEnableX2 := True }            
            //beatCounter.increment()
          }
          default {
          }
        }
        goto(DONE)
      }
    }

    DONE.onEntry {   
      when((io.writeAddress % numTiles) === numTiles-1){
          writeTargetReg := !writeTargetReg
        }
    }

    DONE.whenIsActive {
        
        io.done := True
        goto(LOAD)
    }
  }
  
  io.readDataX1 := bufferX1.readAsync((io.readAddress % numTiles).resized)
  io.readDataW1 := bufferW1.readAsync((io.readAddress % numTiles).resized)
  io.readDataX2 := bufferX2.readAsync((io.readAddress % numTiles).resized)
  io.readDataW2 := bufferW2.readAsync((io.readAddress % numTiles).resized)
  
  io.readDataY1 := bufferY1.readAsync((io.readAddressY % conf.NUM_TILES_Y).resized)
  io.readDataY2 := bufferY2.readAsync((io.readAddressY % conf.NUM_TILES_Y).resized)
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