package gemmacc
import gemmacc.src.PingPongBuffer
import gemmacc.src.PE



import spinal.core._
import spinal.lib._
import spinal.lib.fsm._
import spinal.core.sim._
import scala.util.control.Breaks._
import scala.util.Random
import java.io.PrintWriter
import java.io.File
import gemmacc.SystemConfig

/* case class TileInputType() extends Bundle{
    val X = Bool()  // Input matrix
    val W = Bool()  // Weight matrix
    val A = Bool()  // Possible for future extension, e.g., can be Intermediate Results
    val B = Bool()  // Possible for future extension, e.g., can be Intermediate Results
    // val C = Bool()
    // val Q = Bool()
    // val K = Bool()
    // val V = Bool()
} */

object TileInputType extends SpinalEnum(defaultEncoding=binarySequential) {
    val X = newElement()   // DEFAULT. No Operation or Not specified (If the PE only has one function, use DEFAULT encoding = 0)
    val W  = newElement() // Element-wise matrix addition
    val A  = newElement() // matrix multiplication
    val B  = newElement() // linear unit (SiLU or GeLU)
    val ACC = newElement() // accumulation tile
   
    // Add your special operators here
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
    val ACC = newElement() // custom accumulate operation
    val CLEAR = newElement() //clears PE
    // Add your special operators here
}


case class TilePEIO(conf: SystemConfig) extends Bundle{
    //TileOperationType // If the PE has multiple functions, otherwise no need type === DEFAULT.
    val operation = in(TileOperationType()) default(TileOperationType.DEFAULT)
    // Input data bus
    val inputType = in(TileInputType()) // Which tile is transfering? X, W, or other matrix
    val inputData = slave Stream Bits(conf.W_TILE_SIZE bits) // One input data chunk, e.g., 128 bits
    val inputRow  = in UInt(conf.K_TILE bits) // Which row to store (at the data chunk level). Maybe redundant
    val inputCol  = in UInt(conf.N_TILE bits) // Which col to store
    //val inputNum  = in UInt(conf.wTileDataCount bits) // Global counter of the input data (at the data chunk level). Maybe redundant
    val loadStart = in Bool() // Data transfer has started, and part of the data is ready. For stream processing
    val loadEnd   = in Bool() // Data transfer has ended, and all data is ready. For batch processing

    // Output data bus
    val outputData = master Stream Bits(conf.Y_TILE_SIZE bits) // One output data chunk, e.g., 128 bits (can be different from the input)
    val outputRow  = out UInt(conf.M_TILE bits) // Which row to store (at the data chunk level)
    val outputCol  = out UInt(conf.N_TILE bits) // Which col to store
    //val outputNum  = out UInt(conf.wTileDataCount bits) // Global counter of the input data (at the data chunk level)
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