package gemmacc.src

  import spinal.core._
  import spinal.lib._
  import spinal.lib.fsm._
  import gemmacc.SystemConfig

  class PingPongBuffer(conf: SystemConfig) extends Component {
    
    val M_TILE = conf.M_TILE
    val K_TILE = conf.K_TILE
    val N_TILE = conf.N_TILE
    
    val xTileWidth = conf.X_TILE_SIZE
    val wTileWidth = conf.W_TILE_SIZE
    val yTileWidth = M_TILE * N_TILE * conf.YdataBits 
    val streamWidth = conf.BUS_WIDTH 
    val numTiles = conf.NUM_TILES 
    
    // Multi-Channel Config
    val numChannels = conf.NUM_CHANNELS
    val wordsPerBank = numTiles / numChannels

    val io = new Bundle {
      val dataIn = slave Stream(Bits(conf.X_TILE_SIZE bits)) 
      
      // NEW: Parallel Multi-Channel Streams for W
      val dataInW = Vec(slave Stream(Bits(conf.W_TILE_SIZE bits)), numChannels)
      
      val start  = in Bool()
      val done   = out Bool()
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
      
      val writeDataY    = in Bits(yTileWidth bits)
      val writeEnableY1 = in Bool()
      val writeEnableY2 = in Bool()
    }

    // Update X buffers to only use NUM_PE depth
    val bufferX1 = Mem(Bits(xTileWidth bits), wordCount = conf.NUM_PE)
    val bufferX2 = Mem(Bits(xTileWidth bits), wordCount = conf.NUM_PE)
    val bufferY1 = Mem(Bits(yTileWidth bits), wordCount = conf.NUM_TILES_Y)
    val bufferY2 = Mem(Bits(yTileWidth bits), wordCount = conf.NUM_TILES_Y)

    // Instantiate an array of distinct BRAM banks for W
    val bufferW1 = Array.fill(numChannels)(Mem(Bits(wTileWidth bits), wordCount = wordsPerBank))
    val bufferW2 = Array.fill(numChannels)(Mem(Bits(wTileWidth bits), wordCount = wordsPerBank))

    bufferY1.write(address = io.writeAddressY.resized, data = io.writeDataY, enable = io.writeEnableY1)
    bufferY2.write(address = io.writeAddressY.resized, data = io.writeDataY, enable = io.writeEnableY2)

    // Default Signal Values
    io.dataIn.ready := False
    io.done := False
    io.dataReady := False 

    val readAddressY = io.writeAddress % conf.NUM_TILES_Y

    val writeEnableX1 = False
    val writeEnableX2 = False

    val readTargetReg  = RegInit(False)
    val writeTargetReg = RegInit(False)
    
    // signal to top level that data is ready!
    io.readTarget  := readTargetReg
    io.writeTarget := writeTargetReg

    val slicedXData = io.dataIn.payload.resize(xTileWidth)

    // X Buffer Writing (Standard Serial FSM)
    bufferX1.write(address = (io.writeAddress % conf.NUM_PE).resized, data = slicedXData, enable = writeEnableX1)
    bufferX2.write(address = (io.writeAddress % conf.NUM_PE).resized, data = slicedXData, enable = writeEnableX2)

    when(io.readDone){
      readTargetReg := !readTargetReg
    }

    // FSM for legacy single-channel loading (Used exclusively for X matrix now)
    val fsm = new StateMachine {
      val IDLE   = new State with EntryPoint
      val WORKING = new State
      val LOAD = new State
      val DONE   = new State

      IDLE.whenIsActive {
        when(io.start) { goto(WORKING) }
      }

      WORKING.whenIsActive {
        goto(LOAD)
      }

      LOAD.whenIsActive {
        io.dataIn.ready := True 
        when(io.dataIn.fire) {  
          switch(io.dataType) {
            is(conf.X){
              when(!writeTargetReg) { writeEnableX1 := True } 
              .otherwise { writeEnableX2 := True }            
            }
            default {}
          }
          goto(DONE)
        }
      }

      DONE.whenIsActive {
          io.done := True
          goto(LOAD)
      }
    }

    // ----------------------------------------------------
    // NEW: W Buffer Banked Writing (Parallel Multi-Channel)
    // ----------------------------------------------------
    
    // Write pointers for each independent bank
    val writePtrW = Vec(Reg(UInt(log2Up(wordsPerBank) bits)) init(0), numChannels)

    for (i <- 0 until numChannels) {
      io.dataInW(i).ready := True
      
      when(io.dataInW(i).fire) {
        when(!writeTargetReg) {
          bufferW1(i).write(address = writePtrW(i), data = io.dataInW(i).payload)
        } otherwise {
          bufferW2(i).write(address = writePtrW(i), data = io.dataInW(i).payload)
        }
        writePtrW(i) := (writePtrW(i) + 1).resized
      }
    }

    // Auto-Toggle Write Target:
    // When the final bank (numChannels-1) finishes writing its final word, 
    // the massive 64-tile parallel block is complete. Flip the buffer target automatically.
    when(io.dataInW(numChannels - 1).fire && writePtrW(numChannels - 1) === wordsPerBank - 1) {
      writeTargetReg := !writeTargetReg
    }

    // ----------------------------------------------------
    // Data Routing & Reads
    // ----------------------------------------------------
    
    // X and Y Reads (Direct)
    io.readDataX1 := bufferX1.readSync((io.readAddress % conf.NUM_PE).resized)
    io.readDataX2 := bufferX2.readSync((io.readAddress % conf.NUM_PE).resized)
    
    io.readDataY1 := bufferY1.readSync((io.readAddressY % conf.NUM_TILES_Y).resized)
    io.readDataY2 := bufferY2.readSync((io.readAddressY % conf.NUM_TILES_Y).resized)

    // W Reads (Banked MUX)
    // Interleave addressing: lowest bits select the bank, upper bits select the row inside the bank
    val bankSelect = (io.readAddress % numChannels).resize(log2Up(numChannels) bits)
    val wordAddr   = (io.readAddress / numChannels)
    
    val readDataW1_banks = Vec(for(i <- 0 until numChannels) yield bufferW1(i).readSync(wordAddr.resized))
    val readDataW2_banks = Vec(for(i <- 0 until numChannels) yield bufferW2(i).readSync(wordAddr.resized))

    // CRITICAL TIMING: readSync introduces a 1-cycle delay.
    // The MUX select signal MUST be delayed by 1 cycle so it lines up with the data emerging from the BRAM.
    val bankSelectReg = RegNext(bankSelect)
    
    io.readDataW1 := readDataW1_banks(bankSelectReg)
    io.readDataW2 := readDataW2_banks(bankSelectReg)
  }