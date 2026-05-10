package gemacc.src.sim.seq
trait SystemConfig{
	val OPCODE_WIDTH = 8
	val HBM_ADDR_WIDTH = 40
	val ROW_IDX_WIDTH = 16
	val ROW_TILE_WIDTH = 8
	val COL_IDX_WIDTH = 16
	val COL_TILE_WIDTH = 8
	val PE_ADDR_WIDTH = 32
	val K_TILE = 4
	val N_TILE = 4
	val M_TILE = 4
	val NUM_PE = 2
	val N = 16
	val K = 16
	val M = 16
	val streamWidth = 512
	val numTiles = 64
	val bufSize = 4096
	val XdataBits = 8
	val WdataBits = 8
	val guardBits = 4
	val opcodeWidth = 4
	val PP_SIZE = 100000
	val INST_COUNT = 1000
	val BUS_WIDTH = 512
	val INST_WIDTH = 128
	val LOAD_PP = 1
	val STORE_PP = 2
	val SEND_TO_PE = 3
	val SEND_TO_PE_COL = 4
	val SEND_TO_PE_ROW = 5
	val GET_FROM_PE = 6
	val SYNC_PE = 7
	val WAIT_FINISHED = 8
	val SEND_TO_ACC = 9
	val WAIT_ACC = 10
	val END = 11
	val MUL = 1
	val X = 1
	val W = 2
}

case class Decode(raw: Bits)(implicit cfg: SystemConfig) {
    private var offset = cfg.INST_WIDTH

    // Helper function to slice the bits and move the pointer down
    private def slice(width: Int): Bits = {
        offset -= width
        raw(offset + width - 1 downto offset)
    }    

    def opcode = raw(cfg.INST_WIDTH - 1 downto cfg.INST_WIDTH - cfg.OPCODE_WIDTH)
    val opcode = slice(cfg.OPCODE_WIDTH)
    val arg1 = slice(cfg.HBM_ADDR_WIDTH)
    val arg2 = slice(cfg.PE_ADDR_WIDTH)
    val arg3 = slice(cfg.ROW_IDX_WIDTH)
    val arg4 = slice(cfg.COL_IDX_WIDTH)
    val arg5 = slice(cfg.ROW_TILE_WIDTH)
    val arg6 = slice(cfg.COL_TILE_WIDTH)
    
    assert(offset == 0, s"Instruction mapping error: $offset bits left")
}
    