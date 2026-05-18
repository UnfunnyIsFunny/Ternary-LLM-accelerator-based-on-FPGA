package gemacc.src.sim.seq

import scala.sys.process._
import gemacc.src.sim.seq.PingPongBuffer
import gemacc.src.sim.seq.PE
import gemacc.src.sim.seq.Params
import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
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
import spinal.lib.bus.amba4.axi._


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

  val dataWidth = conf.streamWidth         
  val bytesPerBeat = dataWidth / 8  
  
  val resultReg     = Reg(Bits(conf.Y_TILE_SIZE bits)) init(0)
  val writeAddress = Reg(UInt(log2Up(conf.NUM_TILES) bits)) init(0)
  val writeAddressY = Reg(UInt(log2Up(conf.NUM_TILES_Y) bits)) init(0)
  
  val INST_COUNT = conf.INST_COUNT

  val hbmAxiConfig = Axi4Config(
      addressWidth = 48,  // Adjust to your needs
      dataWidth    = 512, // 512-bit bus as you mentioned earlier
      idWidth      = 4,
      useId        = true,
      useRegion    = false,
      useBurst     = true,
      useLock      = false,
      useCache     = false,
      useSize      = true,
      useQos       = false,
      useLen       = true,
      useLast      = true,
      useResp      = true,
      useProt      = false,
      useStrb      = true
  )

  
  val io = new Bundle {
    val tile = new TilePEIO(conf)

    val dataReady = out Bool()
    val readTarget = out Bool()
    val writeTarget = out Bool()
    //val finalSum = out Vec(Vec(UInt(32 bits), N_TILE), M_TILE)
    val x = out Vec(Vec(UInt(8 bits), K_TILE), M_TILE)
    val w = out Vec(Vec(UInt(8 bits), N_TILE), K_TILE)
    //val enable = out Bool()
    //val startAccumulate = out Bool()
    val writeDone = out Bool()
    val reachedWait = out Bool()
    val reachedLoad = out Bool()
    val instData = in Bits((BUS_WIDTH / INST_WIDTH) bits) // inst_width is 128 bits, so we may load 4 instructions from the global buffer in 1 beat
    val hbmInstrAddress = in UInt(48 bits)
    val hbmReadAddress = out UInt(48 bits) 
    val instWriteAddr = in UInt(log2Up(INST_COUNT) bits)
    val instWriteEnable = out Bool()
    val axi = master(Axi4(hbmAxiConfig))

  }
  io.instWriteEnable := False
  val fetch = InstrFetch(dataWidth = dataWidth)

  fetch.io.axiBus >> io.axi
  val fetchCmd_payload = Reg(UInt(48 bits))
  fetch.io.fetchCmd.payload := fetchCmd_payload
  fetch.io.fetchCmd.valid := False

  io.hbmReadAddress := 0
  val hbmInstrAddress = Reg(UInt(48 bits))
  //io.tile.outputData.ready := True
  io.tile.outputData.valid := False
  io.tile.outputData.payload := resultReg
  io.tile.outputRow := 0
  io.tile.outputCol := 0
  //io.tile.outputNum := 0
  io.tile.compStart := False
  io.tile.compEnd := False
  io.tile.inputData.ready := True

  io.writeDone := False
  io.reachedWait := False
  io.reachedLoad := False
  //io.startAccumulate := False

  val axiReadData = Reg(Bits(conf.BUS_WIDTH bits)) // Incoming from HBM


  val INSTRUCTIONS_PER_FETCH = conf.BUS_WIDTH / conf.INST_WIDTH
  val TOTAL_BEATS_INSTR = (conf.INST_COUNT*conf.INST_WIDTH) / conf.BUS_WIDTH
  // need to know whether little/big endian for this
  val unpackedValuesW = axiReadData.as(Vec(Bits(conf.W_TILE_SIZE bits), conf.BUS_WIDTH / conf.W_TILE_SIZE))
  val unpackedValuesX = axiReadData.as(Vec(Bits(conf.X_TILE_SIZE bits), conf.BUS_WIDTH / conf.X_TILE_SIZE))
  val rawUnpackedValuesInst = axiReadData.as(Vec(Bits(conf.INST_WIDTH bits), INSTRUCTIONS_PER_FETCH))
  val unpackedValuesInst = Vec(Bits(conf.INST_WIDTH bits), conf.BUS_WIDTH / conf.INST_WIDTH)
  for (i <- 0 until (INSTRUCTIONS_PER_FETCH)) { // ensure big endian like in python
    unpackedValuesInst(i) := EndiannessSwap(rawUnpackedValuesInst(i))
  }
  val nextInst = Reg(Bits(conf.INST_WIDTH bits))
  val ppBuf = new PingPongBuffer(conf)
  //val tileTree = new TileTree(N_TILE=N_TILE, M_TILE=M_TILE, NUM_PE=NUM_PE)

  val instBuf = Mem(Bits(INST_WIDTH bits), wordCount = conf.INST_COUNT)
  val instWriteAddr = Reg(UInt(32 bits)) init(0)

  instBuf.write(address = instWriteAddr.resize(log2Up(conf.INST_COUNT) bits), data = nextInst, enable = io.instWriteEnable)
  val pc = Counter(conf.INST_COUNT) // program counter 
  val cnt_inst = Reg(UInt(32 bits)) init(0)
  val writeIdx = Reg(UInt(log2Up(INSTRUCTIONS_PER_FETCH) bits)) init(0) // for writing instruction to buffer
  val currInst = Reg(Bits(INST_WIDTH bits))
  


  val decodedInst = Decode(currInst)(conf) //Decode is from Config
  val matrixType = decodedInst.arg5 // used only for certain operations

  
  var N = conf.N
  var K = conf.K
  var M = conf.M
  val cnt_N_TILE = Counter(N_TILE)
  val cnt_K_TILE = Counter(K_TILE) 
  val cnt_M_TILE = Counter(M_TILE)
  
  val cnt_BEATS_X = Counter(conf.BEATS_PER_TILE_X)
  val cnt_BEATS_W = Counter(conf.BEATS_PER_TILE_W)
  val cnt_BEATS_Y = Counter(conf.BEATS_PER_TILE_Y)



  val cnt_buf = Reg(UInt(log2Up(conf.numTiles) bits)) init(0)
  //val local_cnt_buf = Reg(UInt(log2Up(bufSize)+1 bits)) init(0)
  cnt_buf.simPublic()

  val bufferDrained = Bool()
  bufferDrained := cnt_buf === conf.numTiles-1

  ppBuf.io.start := io.tile.loadStart
  val dataIn_payload = Reg(Bits(conf.X_TILE_SIZE bits))
  ppBuf.io.dataIn.payload := dataIn_payload
  //ppBuf.io.dataIn << io.tile.inputData 

  //io.enable := False
  
  //val matmulFinished = Bool()
  //matmulFinished := cnt_K.willOverflowIfInc && cnt_N.willOverflowIfInc && cnt_M.willOverflowIfInc

  //val accumulateDone = tileTree.io.accumulateDone

  val dataStreamedToPE = RegInit(False) 
  dataStreamedToPE.simPublic()

  val dataWasReady = RegInit(False) 
  dataWasReady.simPublic()

  io.dataReady := ppBuf.io.dataReady
  io.readTarget := ppBuf.io.readTarget
  io.writeTarget := ppBuf.io.writeTarget

  val writeData = resultReg
  resultReg.simPublic()

  val w_word = Bits((K_TILE * N_TILE * conf.WdataBits) bits)
  val x_word = Bits((M_TILE * K_TILE * conf.XdataBits) bits)
  ppBuf.io.writeAddressY := writeAddressY
  ppBuf.io.writeDataY    := resultReg

  //ppBuf.io.dataIn.payload := axiReadData
  //ppBuf.writeAddress := decodedInst.arg2.asUInt // used only for load_pp and store_pp (commented out - not a valid port)
  ppBuf.io.dataIn.valid := False
  ppBuf.io.readAddress := 0

  ppBuf.io.readDone := False // this will be replaced

  //tileTree.io.startAccumulate := io.startAccumulate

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
  //val syncPE = Array.ofDim[Bool](NUM_PE, NUM_PE)
  val startAccumulate = Vec(Bool(), NUM_PE)  
  

  // square PE matrix init, may be rectangular 
  for (i <- 0 until NUM_PE){
    peArray(i) = new Array[PE](NUM_PE)
    //syncPE(i) = new Array[Bool](NUM_PE)
    startAccumulate(i) := False
    for (j <- 0 until NUM_PE){
      val PE_j = new PE(inputWidthX = 8, inputWidthW = 8, accumWidth = 32)
      //syncPE(i)(j) := Bool()
      //syncPE(i)(j) := False
      PE_j.io.x_tile := x_tile
      PE_j.io.w_tile := w_tile
      PE_j.io.enable := False
      PE_j.io.streamW := False
      PE_j.io.streamX := False
        //PE_j.io.enable := syncPE(i)(j)
      PE_j.io.clear := io.tile.loadStart 
      if(j==0){
        PE_j.io.accumulate := startAccumulate(i)
        PE_j.io.accumTile.clearAll()
      } else{
        PE_j.io.accumulate := peArray(i)(j-1).io.accumulate
        PE_j.io.accumTile := peArray(i)(j-1).io.outputTile
        
      }
      peArray(i)(j) = PE_j
    }
  }

  // we simplify by only checking the output of the last pe in a row.

  val peSignals = Vec(
    for (row <- 0 until NUM_PE) yield {
      Vec(
        for (col <- 0 until NUM_PE) yield {
          peArray(row)(col).io
        }
      )
    }
    )


  //tileTree.io.tileOutputs := Vec(peArray.map(_.io.outputTile))

  
  //val stream = Vec(peArray.map(_.io.stream))
  //stream.foreach(_ := False)

  when(io.dataReady) {
    dataWasReady := True
  }

  val fsm = new StateMachine {
    val IDLE   = new State with EntryPoint
    val LOAD_INSTR = new State
    val WRITE_INSTR = new State
    val LOAD = new State
    val STORE = new State
    val START = new State
    val FETCH = new State
    val DECODE = new State
    val DISTRIBUTE = new State
    val SYNC_PE = new State
    val WAIT_PE = new State
    val START_ACCUM = new State
    val WAIT_ACCUM = new State
    val DRAIN_Y = new State
    val FLUSH_Y = new State
    val NEXT = new State
    val DONE = new State

  hbmInstrAddress := io.hbmInstrAddress
  fetchCmd_payload := io.hbmInstrAddress + (cnt_inst * (conf.INST_WIDTH / 8))

    
    IDLE.whenIsActive {
        when(io.tile.loadStart){ 
            goto(LOAD_INSTR)
           // we need to provide address after signaling start 
        }
    }

    LOAD_INSTR.whenIsActive {
      when(cnt_inst < TOTAL_BEATS_INSTR) {
        fetch.io.fetchCmd.valid := True
        

        when(fetch.io.fetchRsp.valid) {
          axiReadData := fetch.io.fetchRsp.payload //.as(Vec(Bits(conf.INST_WIDTH bits), INSTRUCTIONS_PER_FETCH))
          
          writeIdx := 0 
          
          goto(WRITE_INSTR)
        }
      } otherwise {
        goto(FETCH) 
      }
    }

    WRITE_INSTR.whenIsActive {
      io.instWriteEnable := True
      
      nextInst := unpackedValuesInst(writeIdx)
      
      instWriteAddr := cnt_inst + writeIdx 

      writeIdx := writeIdx + 1
      when(writeIdx === (INSTRUCTIONS_PER_FETCH - 1)) {
        cnt_inst := cnt_inst + INSTRUCTIONS_PER_FETCH
        
        goto(LOAD_INSTR)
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
          // this might have to be changed if X and W are different sizes
          writeAddress := decodedInst.arg2.asUInt.resize(writeAddress.getWidth) // write to PP_Buffer
           // extend address by 8 bit to match HBM 48-bit address, then add offset
          io.hbmReadAddress := (((decodedInst.arg1 ## U(0, 8 bits)).asUInt.resize(48)) + decodedInst.arg3.asUInt.resize(48) + decodedInst.arg2.asUInt.resize(48)).resize(48)
           // we assume row major ordering for the following parts. given the base address, we need to 
           // load each element part of the tile into the pp_buffer.
           ppBuf.io.start := True
          goto(LOAD)
        }
        is(conf.STORE_PP) {
          //writeAddressY := decodedInst.arg2.asUInt.resize(writeAddress.getWidth) // write to PP_Buffer
          goto(STORE)
        }
    
	      is(conf.SEND_TO_PE){
          ppBuf.io.readAddress := decodedInst.arg4.asUInt.resize(ppBuf.io.readAddress.getWidth)
          goto(DISTRIBUTE)

        }
	      is(conf.SEND_TO_PE_COL){
        
        }
	      is(conf.SEND_TO_PE_ROW){

        }
	      is(conf.GET_FROM_PE){
          goto(DRAIN_Y)
        }
        is(conf.SYNC_PE){
          goto(SYNC_PE)
        }
        is(conf.WAIT_FINISHED){
          goto(WAIT_PE)
        }
        
	      is(conf.SEND_TO_ACC){
          goto(START_ACCUM)
        }
        is(conf.WAIT_ACC){
          goto(WAIT_ACCUM)
        }
      	is(conf.END){
          goto(DONE)
        }
        default {
        
        }
    }

    }
    LOAD.whenIsActive{
      // in the future, this can be a Map in the config which maps arbitrary matrix types to their corresponding tile sizes.

      /*  for practicality we make the total tile size a multiple of the bus width, this can be changed later.
          this allows us to just pack the data from the hbm directly into a tile within the local buffer 
          the pp buffer however assumes we always load x and then load w. We therefore need to consider 
          a "mode" option for the PP_buffer which tells it what matrix the tile belongs to! */
      
      when(cnt_BEATS_X.value =/= conf.BEATS_PER_TILE_X - 1 && cnt_BEATS_W.value =/= conf.BEATS_PER_TILE_W - 1){
        fetchCmd_payload := io.hbmReadAddress
        fetch.io.fetchCmd.valid := True
        
        ppBuf.io.dataIn.valid   := fetch.io.fetchRsp.valid
        axiReadData             := fetch.io.fetchRsp.payload 



        when(fetch.io.fetchRsp.valid && ppBuf.io.dataIn.ready) {
          when(matrixType === conf.X) {
            dataIn_payload := unpackedValuesX(0) // potential to load multiple tiles at the same time, also pp buf might need "mode command" and seperate payloads for all matrix types
            cnt_BEATS_X.increment()

          } .elsewhen(matrixType === conf.W) {
            dataIn_payload := unpackedValuesW(0)
            cnt_BEATS_W.increment()
          }
          ppBuf.io.readDone := True

        }
      } otherwise{
        goto(FETCH)
      }
    
    }
    STORE.whenIsActive{ // this state is for writing back from pp buf to hbm. first we need to reserver Y for HBM and prove top module with 
                        // Y's address 
      //ppBuf.io.writeDataY :=
      goto(DONE)
    }
    DISTRIBUTE.whenIsActive{
      when(decodedInst.arg3 === conf.X){
        peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg2.asUInt.resize(log2Up(NUM_PE))).x_tile := io.x
        peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg2.asUInt.resize(log2Up(NUM_PE))).streamX := True

      }
      .elsewhen(decodedInst.arg3 === conf.W){
        peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg2.asUInt.resize(log2Up(NUM_PE))).w_tile := io.w
        peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg2.asUInt.resize(log2Up(NUM_PE))).streamW := True


      }
      goto(FETCH)
    }

    SYNC_PE.whenIsActive{
      peSignals(decodedInst.arg2.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg3.asUInt.resize(log2Up(NUM_PE))).enable := True
      io.tile.compStart := True 
      goto(FETCH)

    }

    WAIT_PE.whenIsActive{
        //io.enable := True
      when(peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(decodedInst.arg2.asUInt.resize(log2Up(NUM_PE))).computeDone){
          goto(FETCH)
      }
    }
    START_ACCUM.whenIsActive{
      startAccumulate(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE))) := True
      goto(FETCH)
    }

    WAIT_ACCUM.whenIsActive{
      when(peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(NUM_PE-1).accumulateDone){
        goto(FETCH)
      }
    }

    DRAIN_Y.whenIsActive{
        
        //   ppBuf.io.writeAddressY := writeAddress
        // ppBuf.io.writeDataY    := resultReg
        writeAddressY := decodedInst.arg3.asUInt.resize(writeAddressY.getWidth) //pp_address for y
        // to simplify design, we automatically only consider the last PE/column given the row in argument 1
        // and therefore ignore argument 2. similar to a pipelined systolic array.
        resultReg := peSignals(decodedInst.arg1.asUInt.resize(log2Up(NUM_PE)))(NUM_PE-1).outputTile.asBits  //(decodedInst.arg2.asUInt).asBits 
        io.tile.outputData.valid := True 
        goto(FETCH)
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
  //tileTree.io.clear := isDraining
  
  val writeEnableY1 = RegNext(isDraining && !io.readTarget) init(False) 
  val writeEnableY2 = RegNext(isDraining && io.readTarget) init(False) 

  ppBuf.io.writeEnableY1 := writeEnableY1
  ppBuf.io.writeEnableY2 := writeEnableY2
  ppBuf.bufferY1.simPublic()
  ppBuf.bufferY2.simPublic()

  /* when(writeEnableY1 || writeEnableY2) {
      writeAddress := writeAddress + 1
  } */
}

object TopLevelTestbench extends App {
  //generate config
  

  implicit val tconf: gemacc.src.sim.seq.SystemConfig = new SystemConfig {

  }
  SimConfig.withWave.compile(new TopLevel(tconf)).doSim { dut =>
    
    val num_tests = 1
    var success = 0

    val SIM_BASE_ADDR = 0x0000
    var CURRENT_ADDR = SIM_BASE_ADDR

    val config = AxiMemorySimConfig(maxOutstandingReads = 128)
    val hbmSim = AxiMemorySim(dut.io.axi, dut.clockDomain, config)
    
    hbmSim.start()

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

      def writeMatrixToFile(filename: String, matrix: Array[Array[Int]]): Unit = { // human-readable format
        val writer = new PrintWriter(new File(filename))
        try {
          for (row <- matrix) {
            writer.println(row.mkString(" "))
          }
        } finally {
          writer.close() 
        }
      }
      val working_dir = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/simWorkspace"
      println(s"--- Test $testIdx: Saving Test Matrices to Disk ---")
      writeMatrixToFile(s"$working_dir/x_matrix_$testIdx.txt", matrixX)
      writeMatrixToFile(s"$working_dir/w_matrix_$testIdx.txt", matrixW)

      val x_file = "x_matrix.bin"
      val w_file = "w_matrix.bin"

      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(x_file)))) { out => // binary format for HBM
        val rows = matrixX.length
        val cols = if (rows > 0) matrixX(0).length else 0

        out.writeInt(rows)
        out.writeInt(cols)

        for (row <- matrixX) {
          for (value <- row) {
            out.writeByte(value) 
          }
        }
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $x_file")
      )
      Using(new DataOutputStream(new BufferedOutputStream(new FileOutputStream(w_file)))) { out => 
        val rows = matrixW.length
        val cols = if (rows > 0) matrixW(0).length else 0

        out.writeInt(rows)
        out.writeInt(cols)

        for (row <- matrixW) {
          for (value <- row) {
            out.writeByte(value) 
          }
        }
      }.fold(
        exception => println(s"Failed to write binary file: ${exception}"),
        _ => println(s"Matrix successfully saved to $w_file")
      )
    
      hbmSim.memory.loadBinary(address = CURRENT_ADDR, file = x_file)
      val X_BASE_ADDR = CURRENT_ADDR
      CURRENT_ADDR += tconf.M * tconf.K // all elements are 1 byte
      val W_BASE_ADDR = CURRENT_ADDR
      hbmSim.memory.loadBinary(address = CURRENT_ADDR, file = w_file)
      CURRENT_ADDR += tconf.K * tconf.N
      val Y_BASE_ADDR = CURRENT_ADDR
            // reserve bytes for Y matrix 
      CURRENT_ADDR += tconf.M * tconf.N // assuming 1 byte elements 
      // generate instructions

      println("Compiling instructions..")

      try {
        val pythonOutput = Seq("python", "/home/Chris/Documents/Bachelor Thesis/Custom_Code/hw/spinal/fpga_accelerator/gemacc/src/sim/seq/compiler.py", "0", X_BASE_ADDR.toString, W_BASE_ADDR.toString, Y_BASE_ADDR.toString).!!
        
        println("Compiler finished.")
        println(pythonOutput)
      } catch {
        case e: RuntimeException => 
          println(s"Error running script: ${e.getMessage}")
      }

      
      hbmSim.memory.loadBinary(address = CURRENT_ADDR, file = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/output.bin") // load instructions
      dut.io.hbmInstrAddress #= CURRENT_ADDR

      CURRENT_ADDR += (tconf.INST_COUNT * tconf.INST_WIDTH) / 8


      // reserve bytes for Y matrix 


      //================= TO DO ====================
    
      // provide DUT with all neccessary base address by passing base address to python script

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

      /* println("--- Validating Memory Y ---")
      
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
      } */
    }
    //println(s"Succeeded $success out of $num_tests tests.")
    println(s"Successfully reached storePP.")
  }

}