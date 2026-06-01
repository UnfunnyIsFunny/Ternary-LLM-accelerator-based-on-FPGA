import math

PATH = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/hw/spinal/fpga_accelerator/gemacc/src/sim/seq"

CONFIG = {
	'OPCODE_WIDTH': 8,  # python byte aligned
	'HBM_ADDR_WIDTH': 40,
	'ROW_IDX_WIDTH': 16,
	'ROW_TILE_WIDTH': 8,
	'COL_IDX_WIDTH': 16,
	'COL_TILE_WIDTH': 8,
	'PE_ADDR_WIDTH': 32,
	'K_TILE': 8,
	'N_TILE': 8,
	'M_TILE': 8,
	'NUM_PE': 4,
	'N': 32,
	'K': 32,
	'M': 32,
	'streamWidth': 512,
	'numTiles': 64,
	'bufSize': 4096,
	'XdataBits': 8,
	'WdataBits': 8,
	'guardBits': 4,
    'YdataBits' : 32,
	'opcodeWidth': 4,
    'NUM_TILES' : 64, # FOR input matrices
    'INST_COUNT' : 1000, # how many instructions we hold in the buffer
    'BUS_WIDTH' : 512,
     "LOAD_PP" : int('001', 2),
    "STORE_PP" : int('010', 2),
    "SEND_TO_PE" : int('011', 2),
    "SEND_TO_PE_COL" : int('100', 2),
    "SEND_TO_PE_ROW" : int('101', 2), 
    "GET_FROM_PE" : int('110', 2),
    "SYNC_PE" : int('111', 2),
    "WAIT_FINISHED" : int('1000', 2),
    "SEND_TO_ACC" : int('1001', 2),
    "WAIT_ACC" : int('1010', 2),
    "END" : int('1011', 2),
    "CLEAR_PE" : int('1100', 2),
    "SYNC_PE_ROW" : int('1101', 2),
    "MUL" : 1,
    "X" : 1,
    "W" : 2,
    "PE_SINGLE" : 1,
    "PE_ROW" : 2,
    "PE_COL" : 3,
    "instr_size" : 20000 #Number of instruction our buffer should fit. we define this statically for simplicity, and make it 0.32 mb 
}


OPCODE_WIDTH = CONFIG["OPCODE_WIDTH"]
HBM_ADDR_WIDTH = CONFIG["HBM_ADDR_WIDTH"] #HBM adddress is 48 bits, however the first 20 bits are always 0, meaning we truncate to 
                    #40 bits to have 128 bit instruction size
ROW_IDX_WIDTH = CONFIG["ROW_IDX_WIDTH"]
COL_IDX_WIDTH = CONFIG["COL_IDX_WIDTH"]
PE_ADDR_WIDTH = CONFIG["PE_ADDR_WIDTH"]
ROW_TILE_WIDTH = CONFIG["ROW_TILE_WIDTH"]
COL_TILE_WIDTH = CONFIG["COL_TILE_WIDTH"]


# use all these to generate config scala file
K_TILE = CONFIG["K_TILE"]
N_TILE = CONFIG["N_TILE"]
M_TILE = CONFIG["M_TILE"]
X_WIDTH = CONFIG["XdataBits"] #8bit fp
W_WIDTH = CONFIG["WdataBits"] #ternary
NUM_PE = CONFIG["NUM_PE"] # PE array
N = CONFIG["N"]
K = CONFIG["K"]
M = CONFIG["M"]
assert M % M_TILE == 0 and N % N_TILE == 0 and K % K_TILE == 0, "M, N, K must be divisible by their tile sizes"
UNROLL_FACTOR = 4
PE_COLS = NUM_PE
PE_ROWS = PE_COLS



PP_BASE_ADDR_W = 0
PP_BASE_ADDR_X = 0
PP_BASE_ADDR_Y = 0

opcodes = {
    "LOAD_PP" : int('001', 2),
    "STORE_PP" : int('010', 2),
    "SEND_TO_PE" : int('011', 2),
    "SEND_TO_PE_COL" : int('100', 2),
    "SEND_TO_PE_ROW" : int('101', 2), 
    "GET_FROM_PE" : int('110', 2),
    "SYNC_PE" : int('111', 2),
    "WAIT_FINISHED" : int('1000', 2),
    "SEND_TO_ACC" : int('1001', 2),
    "WAIT_ACC" : int('1010', 2),
    "END" : int('1011', 2),
    "CLEAR_PE" : int('1100', 2),
    "SYNC_PE_ROW" : int('1101', 2),
    "MUL" : 1,
    "X" : 1,
    "W" : 2,
} # add end instruction that leads back to idle state
# register for instruction length 
pe_opcodes = {"MUL" : 1}

mode_codes = {"X" : 1, "W" : 2, "Y" : 3}
