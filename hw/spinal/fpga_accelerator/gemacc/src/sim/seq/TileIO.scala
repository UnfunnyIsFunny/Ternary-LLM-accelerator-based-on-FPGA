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

case class TileInputType() extends Bundle{
    val X = Bool()  // Input matrix
    val W = Bool()  // Weight matrix
    val A = Bool()  // Possible for future extension, e.g., can be Intermediate Results
    val B = Bool()  // Possible for future extension, e.g., can be Intermediate Results
    // val C = Bool()
    // val Q = Bool()
    // val K = Bool()
    // val V = Bool()
}

object TileOperationType extends SpinalEnum(defaultEncoding=binarySequential) {
    val DEFAULT = newElement()   // DEFAULT. No Operation or Not specified (If the PE only has one function, use DEFAULT encoding = 0)
    val ADD  = newElement() // Element-wise matrix addition
    val MUL  = newElement() // matrix multiplication
    val XLU  = newElement() // linear unit (SiLU or GeLU)
    val EMB  = newElement() // Embedding
    val NORM = newElement() // layer norm, RMS Norm
    val CONV = newElement() // convolution
    val SMAX = newElement() // soft-max
    // Add your special operators here
}

trait SystemConfig{
    // value level configuration
    val dataBits = 8 // how many bits each value uses
    val XdataBits = 8//
    val WdataBits = 8
    // Tile level configuration
    // The tile shape can be squares, e.g., 32x32 for X, W, and Y. But I use this example for future extension  
    val tileRowsX = 32  
    val tileColsX = 128 // 128 x 8 = 1024 bits --> 8 input chunks per row, 32 x 8 = 256 cycles to load the X tile
    val tileRowsW = 128 // The weight can be transposed while loading to enable easier vector dot product in GEMM if needed.
    val tileColsW = 64
    val tileRowsY = 32 
    val tileColsY = 64
    val wTileIOChunk = 128 // how may bits for transfering the data from/to PEs
    val wTileDataShape = 8  // 8-bit, max size = 256
    val wTileDataCount = 16 // 16-bit, max length = 65536

    // Add any configurations of your accelerator......
}

case class TilePEIO(conf: SystemConfig) extends Bundle{
    //TileOperationType // If the PE has multiple functions, otherwise no need type === DEFAULT.
    val operation = in(TileOperationType()) default(TileOperationType.DEFAULT)
    // Input data bus
    val inputType = in(TileInputType()) // Which tile is transfering? X, W, or other matrix
    val inputData = slave Stream Bits(conf.wTileIOChunk bits) // One input data chunk, e.g., 128 bits
    val inputRow  = in UInt(conf.wTileDataShape bits) // Which row to store (at the data chunk level). Maybe redundant
    val inputCol  = in UInt(conf.wTileDataShape bits) // Which col to store
    val inputNum  = in UInt(conf.wTileDataCount bits) // Global counter of the input data (at the data chunk level). Maybe redundant
    val loadStart = in Bool() // Data transfer has started, and part of the data is ready. For stream processing
    val loadEnd   = in Bool() // Data transfer has ended, and all data is ready. For batch processing

    // Output data bus
    val outputData = master Stream Bits(conf.wTileIOChunk bits) // One output data chunk, e.g., 128 bits (can be different from the input)
    val outputRow  = out UInt(conf.wTileDataShape bits) // Which row to store (at the data chunk level)
    val outputCol  = out UInt(conf.wTileDataShape bits) // Which col to store
    val outputNum  = out UInt(conf.wTileDataCount bits) // Global counter of the input data (at the data chunk level)
    val compStart  = out Bool() // Computation has started, and part of the result is ready. For stream processing
    val compEnd    = out Bool() // Computation has ended, and all results are ready. For batch processing

    // Input and Output Behavior
    // 1. io.loadStart indicates the PE should accept data now. io.loadStart is "1" till loading ends
    // 2. when io.inputData.fire, put the data to the internal buffer according to io.inputType
    //    The PE and global controller use the Row, Col, Num to sync the data chunk position, so that data is load/store correctly
    //    Required: accept new data will clear io.compEnd 
    //    Optional: when part of the data is loaded, start computing in streaming manner.
    // 3. io.loadEnd indicates all data has been loaded. io.loadEnd only lasts for 1 clock cycle
    // 
    // 4. io.compStart indicates the PE starts computation. 
    //    Required: The io.loadStart and io.loadEnd are "0" in this stage. (global controller behavior)
    //    Optional: Send out the valid results chunk by chunk.
    // 5. io.compEnd incidates the PE has finished computation. The io.compStart and io.compEnd stay "1" until all results are sent OR new input data arrives 
    // 6. By default, the PE sends out results. However, the global controller can continue to push data into the PE without accept the results. 
    //    If the results are sent out, then clear the intermediate results and accumulators, otherwise keep these intermediate results and continue accumulation.
    
}


// case class TileOperationType() extends Bundle{
//     val ADD = Bool()  // Element-wise matrix addition
//     val MUL = Bool()  // matrix multiplication
//     val XLU = Bool()  // linear unit (SiLU or GeLU)
//     val EMB = Bool()  // Embedding
//     val NORM = Bool() // layer norm, RMS Norm
//     val CONV = Bool() // convolution
//     val SMAX = Bool() // soft-max
//     val ATTN = Bool() // Special operators in Attention
// }