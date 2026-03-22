package ternaryGEMM

import spinal.core._

// We pass the matrix dimension (N) and the bit-width of our numbers as parameters
class NaiveMatrixMult(val M: Int, val N: Int, val K: Int, val dataWidth: Int) extends Component {
  
  // 1. Define the input and output sizes
  // Multiplying two numbers doubles the bit width. 
  // Adding N of those products together requires an extra log2(N) bits to prevent overflow.
  val outWidth = (dataWidth * 2) + log2Up(N)

  val io = new Bundle {
    // A 2D array (Vector of Vectors) for the input matrices
    val matrixA = in Vec(Vec(SInt(dataWidth bits), K), M)
    val matrixB = in Vec(Vec(SInt(dataWidth bits), N), K)
    
    // A 2D array for the output matrix
    val matrixC = out Vec(Vec(SInt(outWidth bits), N), M)
  }

  // 2. Hardware Generation Loops
  // Note: These Scala loops run during COMPILATION to stamp out hardware gates.
  // They do not run during the actual operation of the chip.
  for (i <- 0 until M) {
    for (j <- 0 until N) {
      
      // Calculate the dot product for row i of A and column j of B
      // This creates a collection of N hardware multipliers
      val products = for (k <- 0 until K) yield {
        io.matrixA(i)(k) * io.matrixB(k)(j)
      }
      
      // Use Scala's 'reduce' function to build an adder tree
      // This automatically wires up the outputs of the multipliers into adders
      io.matrixC(i)(j) := products.reduce(_ + _).resized
    }
  }
}
