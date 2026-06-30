package gemmacc
import spinal.core._
import spinal.lib.bus.amba4.axi._
trait SystemConfig{
	val num_tests = 1
	val OPCODE_WIDTH = 8
	val HBM_ADDR_WIDTH = 40
	val ROW_IDX_WIDTH = 16
	val ROW_TILE_WIDTH = 8
	val COL_IDX_WIDTH = 16
	val COL_TILE_WIDTH = 8
	val PE_ADDR_WIDTH = 32
	val K_TILE = 8
	val N_TILE = 32
	val M_TILE = 8
	val NUM_PE = 4
	val N = 512
	val K = 512
	val M = 512
	val addressWidth = 48
	val NUM_CHANNELS = 1
	val XdataBits = 8
	val WdataBits = 2
	val guardBits = 4
	val YdataBits = 16
	val opcodeWidth = 4
	val NUM_TILES = 16
	val INST_COUNT = 16384
	val BUS_WIDTH = 512
	val X = 1
	val W = 2
	val PE_SINGLE = 1
	val PE_ROW = 2
	val PE_COL = 3
	val instr_size = 20000
	val INST_WIDTH = 128
	val X_TILE_SIZE = 512
	val W_TILE_SIZE = 512
	val Y_TILE_SIZE = 4096
	val BEATS_PER_TILE_X = 1
	val BEATS_PER_TILE_W = 1
	val BEATS_PER_TILE_Y = 8
	val NUM_TILES_Y = 4
	val AXI_DATA_SIZE = log2Up(512/8)
	val BYTES_PER_BEAT = 64
	val axiConfig = Axi4Config(
            addressWidth = 48,
            dataWidth = 512,
            idWidth = 6,
            useStrb = true,
            useBurst = true,
            useId = true, // for simulation purpose
            useLock = false,
            useRegion = false,
            useCache = false,
            useProt = false,
            useQos = false,
            useLen = true
        )
}
trait OpCodes{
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
	val CLEAR_PE = 12
	val SYNC_PE_ROW = 13
	val ASSIGN = 14
	val ADD = 15
	val LOOP = 16
	val COPY = 17
	val DISTRIBUTE_AND_SYNC_ALL = 18
	val SEND_TO_ACC_ALL = 19
	val WAIT_ACC_ALL = 20
	val WAIT_FINISHED_ALL = 21
	val LOAD_TILES = 22
	val MUL = 1
	val X = 1
	val W = 2
}
trait PeOpCodes{
	val MUL = 1
}

case class Decode(raw: Bits)(implicit cfg: SystemConfig) {
    private var offset = cfg.INST_WIDTH

    // Helper function to slice the bits and move the pointer down
    private def slice(width: Int): Bits = {
        offset -= width
        raw(offset + width - 1 downto offset)
    }    

    val opcode = slice(cfg.OPCODE_WIDTH)
    val arg1 = slice(cfg.HBM_ADDR_WIDTH)
    val arg2 = slice(cfg.PE_ADDR_WIDTH)
    val arg3 = slice(cfg.ROW_IDX_WIDTH)
    val arg4 = slice(cfg.COL_IDX_WIDTH)
    val arg5 = slice(cfg.ROW_TILE_WIDTH)
    val arg6 = slice(cfg.COL_TILE_WIDTH)
    
    assert(offset == 0, s"Instruction mapping error: $offset bits left")
}
    