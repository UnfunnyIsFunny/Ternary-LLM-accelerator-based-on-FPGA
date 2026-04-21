package gemacc.src.sim.naive

import spinal.core._
import spinal.core.sim._
import scala.io.Source
import gemacc.src.sim.naive.NaiveMatrixMult

object MatrixSim extends App {
  SimConfig.withWave.compile(new NaiveMatrixMult(M = 4, N=4, K=4, dataWidth = 8)).doSim { dut =>
    
    val file = Source.fromFile("test_vectors.txt")
    var testCount = 0
    val N = 4
    val M = 4
    val K = 4

    for (line <- file.getLines()) {
      // Split the line by spaces and convert to an array of integers
      val vals = line.trim.split(" ").map(_.toInt)

      for (i <- 0 until M){
        for (j <- 0 until K){
          dut.io.matrixA(i)(j) #= vals(i*K + j)
        }
      }
      for (i <- 0 until K){
        for (j <- 0 until N){
          dut.io.matrixB(i)(j) #= vals(M*K + i*N + j)
        }
      }
      
     
      sleep(10)

      for (i <- 0 until M){
        for (j <- 0 until N){
          assert(dut.io.matrixC(i)(j).toInt == vals(M*K+N*K + i*N + j),  s"Test $testCount Failed: C$i$j")
        }
      }
      testCount += 1
    }

    file.close()
    println(s"SUCCESS! Passed $testCount test vectors.")
  }
}
