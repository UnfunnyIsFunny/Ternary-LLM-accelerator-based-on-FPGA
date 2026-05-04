package gemacc.src.sim.seq


class Params {
    val K_TILE = 4
    val N_TILE = 4
    val M_TILE = 4  
    val NUM_PE = 4
    val N = 16
    val K = 16
    val M = 16
    val streamWidth = 512 //bits, in this case we use the same width as for the FPGA
    val numTiles = 64
    val bufSize = 4096 // bytes, size of buffer we want
    val XdataBits = 8
    val WdataBits = 8
    val guardBits = 4 // how many guard bits we add to the accumulator to prevent overflow in future designs
    val opcodeWidth = 4
    // also need number of tiles we fit per buffer
}
