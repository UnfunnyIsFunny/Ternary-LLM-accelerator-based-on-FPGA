import sys
import time, datetime
"""Configuration constants for gemacc simulation.
"""
PATH = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/hw/spinal/fpga_accelerator/gemacc/src/sim/seq"

CONFIG = {
	'OPCODE_WIDTH': 8,  # python byte aligned
	'HBM_ADDR_WIDTH': 40,
	'ROW_IDX_WIDTH': 16,
	'ROW_TILE_WIDTH': 8,
	'COL_IDX_WIDTH': 16,
	'COL_TILE_WIDTH': 8,
	'PE_ADDR_WIDTH': 32,
	'K_TILE': 4,
	'N_TILE': 4,
	'M_TILE': 4,
	'NUM_PE': 2,
	'N': 16,
	'K': 16,
	'M': 16,
	'streamWidth': 512,
	'numTiles': 64,
	'bufSize': 4096,
	'XdataBits': 8,
	'WdataBits': 8,
	'guardBits': 4,
	'opcodeWidth': 4,
    'PP_SIZE' : 100000,
    'INST_COUNT' : 1000, # how many instructions we hold in the buffer
    'BUS_WIDTH' : 512
}
CONFIG['INST_WIDTH'] = CONFIG['OPCODE_WIDTH'] + CONFIG['HBM_ADDR_WIDTH'] + CONFIG['PE_ADDR_WIDTH'] + CONFIG['ROW_IDX_WIDTH'] + CONFIG['COL_IDX_WIDTH'] + CONFIG['ROW_TILE_WIDTH'] + CONFIG['COL_TILE_WIDTH']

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
UNROLL_FACTOR = 2
PE_COLS = NUM_PE
PE_ROWS = PE_COLS


PP_SIZE = CONFIG["PP_SIZE"] # ping pong buffer size in bits, ideally have it fit tiles for all PE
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
    "MUL" : 1,
    "X" : 1,
    "W" : 2,
} # add end instruction that leads back to idle state
# register for instruction length 
pe_opcodes = {"MUL" : 1}

mode_codes = {"X" : 1, "W" : 2}

for name, opcode in opcodes.items():
    CONFIG[name] = opcode

# to-do: add zero padding for matrices which do not fit the shape expected by FPGA.

if __name__ == "__main__":
    #compile to instructions
    ts1 = time.time()
    MODE = int(sys.argv[1])
    print(f"Mode selected: {MODE}" )
    HBM_BASE_ADDR_X = sys.argv[2] 
    HBM_BASE_ADDR_W = sys.argv[3]
    HBM_BASE_ADDR_Y = sys.argv[4]
    assert MODE == 0 and PE_ROWS==PE_COLS or not MODE == 0, "When using output stationary mode PE array should be of square shape"


    instrs_txt = []
    # split matrices into tiles based on coordinates
    match MODE:
        case 0: # output stationary
            # generate PE mapping for each tile
            coords_x = {}
            for i in range(0, M// M_TILE):
                for j in range(0, K// K_TILE):
                    if i not in coords_x:
                        coords_x[i]=[]
                    coords_x[i].append((i, j)) 

            coords_w = {}
            for j in range(0, N // N_TILE):
                for i in range(0, K // K_TILE):
                    if j not in coords_w:
                        coords_w[j]=[]
                    coords_w[j].append((i, j)) 

            coords_y = []
            for i in range(0, M // M_TILE):
                for j in range(0, N // N_TILE):
                    coords_y.append((i, j)) 

            for y_ptr in range(0, len(coords_y), UNROLL_FACTOR):
                for k in range(0, K // K_TILE, UNROLL_FACTOR):
                    for u in range(UNROLL_FACTOR):
                        if y_ptr + u >= len(coords_y):
                            break 
                            
                        current_row = coords_y[y_ptr + u][0]
                        current_col = coords_y[y_ptr + u][1]
                        rows = coords_x[current_row]
                        cols = coords_w[current_col]

                        # LOAD X 
                        for pe in range(UNROLL_FACTOR):
                            tile_addr_hbm = HBM_BASE_ADDR_X # + rows[k+pe][0]*K*M_TILE + rows[k+pe][1]*K_TILE this will be done on fpga
                            tile_addr_pp = PP_BASE_ADDR_X + u
                            load_txt = f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {rows[k+pe][0]*K*M_TILE} {rows[k+pe][1]*K_TILE} {M_TILE} {K_TILE}"
                            instrs_txt.append(load_txt)
                            send_txt = f"SEND_TO_PE {u} {pe} X {tile_addr_pp}"
                            instrs_txt.append(send_txt)
                        
                        # LOAD W 
                        for pe in range(UNROLL_FACTOR):
                            tile_addr_hbm = HBM_BASE_ADDR_W # + cols[k+pe][0]*N*K_TILE + cols[k+pe][1]*N_TILE this will be done on fpga
                            tile_addr_pp = PP_BASE_ADDR_W + i 
                            load_txt = f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {cols[k+pe][0]*N*K_TILE} {cols[k+pe][1]*N_TILE} {K_TILE} {N_TILE}" 
                            instrs_txt.append(load_txt)
                            send_txt = f"SEND_TO_PE {u} {pe} W {tile_addr_pp}"
                            instrs_txt.append(send_txt)
                    
                    # COMPUTE 
                    for row in range(PE_ROWS):
                        for col in range(PE_COLS):
                            sync_txt = f"SYNC_PE MUL {row} {col}"
                            instrs_txt.append(sync_txt)
                            
                    wait_txt = f"WAIT_FINISHED {PE_ROWS-1} {PE_COLS-1}"
                    instrs_txt.append(wait_txt)

                    # ACCUMULATE 
                    for row in range(PE_ROWS):
                        acc_txt = f"SEND_TO_ACC {row}"
                        instrs_txt.append(acc_txt)
                    wait_txt = f"WAIT_ACC {PE_ROWS-1}"
                    instrs_txt.append(wait_txt)
                # STORE 

                for row in range(PE_ROWS):
                    tile_addr_hbm = HBM_BASE_ADDR_Y # + coords_y[y_ptr + u][0]*N*M_TILE + coords_y[y_ptr + u][1]*N_TILE
                    get_txt = f"GET_FROM_PE {row} {PE_COLS-1} {PP_BASE_ADDR_Y+row}"
                    
                    store_txt = f"STORE_PP {tile_addr_hbm} {PP_BASE_ADDR_Y+row} {coords_y[y_ptr + u][0]*N*M_TILE} {coords_y[y_ptr + u][1]*N_TILE} {M_TILE} {K_TILE}" 
                    instrs_txt.append(get_txt)
                    instrs_txt.append(store_txt)
        case 1: # weight stationary
            pass
        case 2: # activation stationary
            pass 
    instrs_txt.append('END') # signal end to global controller
    # save instructions for debugging
    with open("instructions.asm", "w+") as f:
        
        for instr in instrs_txt:
            f.write(instr+"\n") 
        print("Done writing instructions to file..")   
    
    #with open("instructions.asm", "r") as f:
    # assemble instructions into machine code
    machine_code = []
    for instr in instrs_txt:
        operands = instr.split(" ")
        op = operands[0]
        match op:
            case "LOAD_PP":
                # f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {M} {K} {M_TILE} {K_TILE}"
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                tile_addr_hbm = int(operands[1]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                m = int(operands[3]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                k = int(operands[4]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                m_tile = int(operands[5]).to_bytes(ROW_TILE_WIDTH//8, byteorder="big")
                n_tile = int(operands[6]).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                instr += op_code + tile_addr_hbm + tile_addr_pp + m + k + m_tile + n_tile
                machine_code.append(instr)

            case "STORE_PP" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                tile_addr_hbm = int(operands[1]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                m = int(operands[3]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                k = int(operands[4]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                m_tile = int(operands[5]).to_bytes(ROW_TILE_WIDTH//8, byteorder="big")
                n_tile = int(operands[6]).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                instr += op_code + tile_addr_hbm + tile_addr_pp + m + k + m_tile + n_tile
                machine_code.append(instr)
            
            case "SEND_TO_PE" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[2]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                mode = int(mode_codes[operands[3]]).to_bytes((ROW_TILE_WIDTH//8), byteorder = "big")
                tile_addr_pp = int(operands[4]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH) + tile_addr_pp + row_idx + col_idx +  mode  + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SEND_TO_PE_COL" :
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                col_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                mode = int(mode_codes[operands[2]]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH) + tile_addr_pp + col_idx + mode + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SEND_TO_PE_ROW":
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                mode = int(mode_codes[operands[2]]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH) + tile_addr_pp + row_idx + mode + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "GET_FROM_PE" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[2]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH) + tile_addr_pp + row_idx + col_idx + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SYNC_PE" :
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                sync_op = int(pe_opcodes[operands[1]]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                row_idx = int(operands[2]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[3]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                instr += op_code + sync_op + (0).to_bytes(PE_ADDR_WIDTH//8) + row_idx + col_idx + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "WAIT_FINISHED" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[2]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + (0).to_bytes(PE_ADDR_WIDTH//8) + row_idx + col_idx + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SEND_TO_ACC" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + (0).to_bytes(PE_ADDR_WIDTH//8) + row_idx + (0).to_bytes(COL_IDX_WIDTH//8) + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "WAIT_ACC" :
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + (0).to_bytes(PE_ADDR_WIDTH//8) + row_idx + (0).to_bytes(COL_IDX_WIDTH//8) + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            case "END" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes((CONFIG["INST_WIDTH"]-OPCODE_WIDTH)//8, byteorder="big")


                
    final_payload = b"".join(machine_code)

    with open("output.bin", "wb") as f:
        f.write(final_payload)


    config_txt = "package gemacc.src.sim.seq\n"
    config_txt += "trait SystemConfig{"
    for key, value in CONFIG.items():
        if isinstance(value, str):
            config_txt += f"\n\tval {key} = \"{value}\""
        else:
            config_txt += f"\n\tval {key} = {value}"
    config_txt += "\n}\n"

    config_txt += """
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
    """


    with open(PATH+"/"+"config.scala", "w+") as f:
        f.write(config_txt)
    ts2 = time.time()
    print(f"Finished. Compile time: {(ts2-ts1)*1000} ms.")




