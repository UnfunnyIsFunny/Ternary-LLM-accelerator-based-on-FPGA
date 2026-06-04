import sys
import time, datetime
import math
import yaml

def bytes_to_bit(by, n):
    bi = "{:0{l}b}".format(int.from_bytes(by, byteorder='big'), l=len(by) * 8)[:n]
    return ' '.join([bi[i:i + 8] for i in range(0, len(bi), 8)])

"""Configuration constants for gemacc simulation mapped from YAML."""

with open("config.yaml", "r") as f:
    yaml_config = yaml.safe_load(f)

CONFIG = yaml_config["config"]
opcodes = yaml_config["opcodes"]
pe_opcodes = yaml_config["pe_opcodes"]
mode_codes = yaml_config["mode_codes"]

OPCODE_WIDTH = CONFIG["OPCODE_WIDTH"]
HBM_ADDR_WIDTH = CONFIG["HBM_ADDR_WIDTH"]
PE_ADDR_WIDTH = CONFIG["PE_ADDR_WIDTH"]
ROW_IDX_WIDTH = CONFIG["ROW_IDX_WIDTH"]
COL_IDX_WIDTH = CONFIG["COL_IDX_WIDTH"]
ROW_TILE_WIDTH = CONFIG["ROW_TILE_WIDTH"]
COL_TILE_WIDTH = CONFIG["COL_TILE_WIDTH"]

M = CONFIG["M"]
M_TILE = CONFIG["M_TILE"]
K = CONFIG["K"]
K_TILE = CONFIG["K_TILE"]
N = CONFIG["N"]
N_TILE = CONFIG["N_TILE"]

sys_params = yaml_config["system_parameters"]
UNROLL_FACTOR = sys_params["UNROLL_FACTOR"]
PE_ROWS = sys_params["PE_ROWS"]
PE_COLS = sys_params["PE_COLS"]
PING_BASE_ADDR_X = sys_params["PP_BASE_ADDR_X"]


PING_BASE_ADDR_W = sys_params["PP_BASE_ADDR_W"]
PP_BASE_ADDR_Y = sys_params["PP_BASE_ADDR_Y"]

PONG_BASE_ADDR_X = PING_BASE_ADDR_X + UNROLL_FACTOR*UNROLL_FACTOR
PONG_BASE_ADDR_W = PING_BASE_ADDR_W + UNROLL_FACTOR*UNROLL_FACTOR


if __name__ == "__main__":
    ts1 = time.time()
    CONFIG['INST_WIDTH'] = CONFIG['OPCODE_WIDTH'] + CONFIG['HBM_ADDR_WIDTH'] + CONFIG['PE_ADDR_WIDTH'] + CONFIG['ROW_IDX_WIDTH'] + CONFIG['COL_IDX_WIDTH'] + CONFIG['ROW_TILE_WIDTH'] + CONFIG['COL_TILE_WIDTH']

    MODE = int(sys.argv[1])
    print(f"Mode selected: {MODE}" )
    if len(sys.argv) > 2:
        HBM_BASE_ADDR_X = sys.argv[2] 
        HBM_BASE_ADDR_W = sys.argv[3]
        HBM_BASE_ADDR_Y = sys.argv[4]
    else:
        HBM_BASE_ADDR_X = 0
        HBM_BASE_ADDR_W = 0
        HBM_BASE_ADDR_Y = 0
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
            print(coords_y)
            for y_ptr in range(0, len(coords_y), UNROLL_FACTOR):
                
                # 1. Pre-calculate valid 'u' blocks to avoid duplicating boundary 
                # checks in both the Prologue and the Prefetch phases.
                valid_u_blocks = []
                for u in range(UNROLL_FACTOR):
                    if y_ptr + u >= len(coords_y):
                        break 
                    
                    current_row = coords_y[y_ptr + u][0]
                    current_col = coords_y[y_ptr + u][1]
                    valid_u_blocks.append({
                        'u': u,
                        'rows': coords_x[current_row],
                        'cols': coords_w[current_col]
                    })

                k_steps = list(range(0, K // K_TILE, UNROLL_FACTOR))

                
                ping_write = False # START BY FILLING PING BUFFER
                ping_read = True
                # load first K 
                if k_steps:
                    first_k = k_steps[0]
                    for block in valid_u_blocks:
                        u, rows, cols = block['u'], block['rows'], block['cols']
                        
                        # Load X first k
                        for pe in range(UNROLL_FACTOR):
                            tile_addr_pp = PING_BASE_ADDR_X + pe
                            if u == 0: 
                                tile_addr_hbm = HBM_BASE_ADDR_X 
                                load_txt = f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {rows[first_k+pe][0]} {rows[first_k+pe][1]} X"
                                instrs_txt.append(load_txt)
                        
                        # Load W first k
                        for pe in range(UNROLL_FACTOR):
                            tile_addr_hbm = HBM_BASE_ADDR_W 
                            tile_addr_pp = PING_BASE_ADDR_W + (u * UNROLL_FACTOR) + pe
                            load_txt = f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {cols[first_k+pe][0]} {cols[first_k+pe][1]} W"
                            instrs_txt.append(load_txt)

                # DISTRIBUTE -> Compute -> Prefetch Next -> Wait
                for i, current_k in enumerate(k_steps):
                    PP_BUF_BASE_ADDR_X_WRITE = PING_BASE_ADDR_X if ping_write else PONG_BASE_ADDR_X
                    PP_BUF_BASE_ADDR_W_WRITE = PING_BASE_ADDR_W if ping_write else PONG_BASE_ADDR_W
                    
                    PP_BUF_BASE_ADDR_X_READ = PING_BASE_ADDR_X if ping_read else PONG_BASE_ADDR_X
                    PP_BUF_BASE_ADDR_W_READ = PING_BASE_ADDR_W if ping_read else PONG_BASE_ADDR_W
                    # DISTRIBUTE
                    for block in valid_u_blocks:
                        u = block['u']
                        for pe in range(UNROLL_FACTOR):
                            tile_addr_pp_x = PP_BUF_BASE_ADDR_X_READ + pe
                            if u == 0:
                                send_txt = f"SEND_TO_PE_COL {pe} X {tile_addr_pp_x}"
                                instrs_txt.append(send_txt)
                                
                            tile_addr_pp_w = PP_BUF_BASE_ADDR_W_READ + (u * UNROLL_FACTOR) + pe
                            send_txt = f"SEND_TO_PE {u} {pe} W {tile_addr_pp_w}"
                            instrs_txt.append(send_txt)
                    ping_read = not ping_read
                    # START COMPUTE
                    for row in range(PE_ROWS):
                        sync_txt = f"SYNC_PE_ROW MUL {row}"
                        instrs_txt.append(sync_txt)

                    # REFETCH NEXT BLOCK k+1
                    if i + 1 < len(k_steps):
                        next_k = k_steps[i + 1]
                        for block in valid_u_blocks:
                            u, rows, cols = block['u'], block['rows'], block['cols']
                            # Prefetch Next X 
                            for pe in range(UNROLL_FACTOR):
                                tile_addr_pp = PP_BUF_BASE_ADDR_X_WRITE + pe
                                if u == 0: 
                                    tile_addr_hbm = HBM_BASE_ADDR_X 
                                    load_txt = f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {rows[next_k+pe][0]} {rows[next_k+pe][1]} X"
                                    instrs_txt.append(load_txt)
                            
                            # Prefetch Next W 
                            for pe in range(UNROLL_FACTOR):
                                tile_addr_hbm = HBM_BASE_ADDR_W 
                                tile_addr_pp = PP_BUF_BASE_ADDR_W_WRITE + (u * UNROLL_FACTOR) + pe
                                load_txt = f"LOAD_PP {tile_addr_hbm} {tile_addr_pp} {cols[next_k+pe][0]} {cols[next_k+pe][1]} W"
                                instrs_txt.append(load_txt)
                    ping_write = not ping_write
                    # WAIT FOR COMPUTE
                    wait_txt = f"WAIT_FINISHED {PE_ROWS-1} {PE_COLS-1}"
                    instrs_txt.append(wait_txt)

                    # ACCUMULATE
                    for row in range(PE_ROWS):
                        acc_txt = f"SEND_TO_ACC {row}"
                        instrs_txt.append(acc_txt)
                    wait_txt = f"WAIT_ACC {PE_ROWS-1}"
                    instrs_txt.append(wait_txt)

                for row in range(PE_ROWS):
                    tile_addr_hbm = HBM_BASE_ADDR_Y # + coords_y[y_ptr + u][0]*N*M_TILE + coords_y[y_ptr + u][1]*N_TILE
                    get_txt = f"GET_FROM_PE {row} {PE_COLS-1} {PP_BASE_ADDR_Y+row}"
                    
                    store_txt = f"STORE_PP {tile_addr_hbm} {PP_BASE_ADDR_Y+row} {coords_y[y_ptr + row][0]} {coords_y[y_ptr + row][1]} Y" 
                    instrs_txt.append(get_txt)
                    instrs_txt.append(store_txt)
                clear_txt = "CLEAR_PE"
                instrs_txt.append(clear_txt)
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
                tile_addr_hbm = (int(operands[1]) >> 8).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                m = int(operands[3]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                k = int(operands[4]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                m_tile = mode_codes[operands[5]].to_bytes(ROW_TILE_WIDTH//8, byteorder="big")
                n_tile = int(0).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                instr += op_code + tile_addr_hbm + tile_addr_pp + m + k + m_tile + n_tile
                machine_code.append(instr)

            case "STORE_PP" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                tile_addr_hbm = (int(operands[1]) >> 8).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                m = int(operands[3]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                k = int(operands[4]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                m_tile = mode_codes[operands[5]].to_bytes(ROW_TILE_WIDTH//8, byteorder="big")
                n_tile = int(0).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                instr += op_code + tile_addr_hbm + tile_addr_pp + m + k + m_tile + n_tile
                machine_code.append(instr)
            
            case "SEND_TO_PE" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[2]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                mode = int(mode_codes[operands[3]]).to_bytes((ROW_TILE_WIDTH//8), byteorder = "big")
                tile_addr_pp = int(operands[4]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + tile_addr_pp + row_idx + col_idx +  mode  + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SEND_TO_PE_COL" :
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                col_idx = int(operands[1]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                mode = int(mode_codes[operands[2]]).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + tile_addr_pp + (0).to_bytes(ROW_IDX_WIDTH//8) + col_idx + mode +  (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SEND_TO_PE_ROW":
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                mode = int(mode_codes[operands[2]]).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + tile_addr_pp + row_idx + (0).to_bytes(COL_IDX_WIDTH//8) + mode +  (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "GET_FROM_PE" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = int(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[2]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8) + tile_addr_pp + row_idx + col_idx + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SYNC_PE" :
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                sync_op = int(pe_opcodes[operands[1]]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                row_idx = int(operands[2]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(operands[3]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                instr += op_code + sync_op + (0).to_bytes(PE_ADDR_WIDTH//8) + row_idx + col_idx + (0).to_bytes(ROW_TILE_WIDTH//8) + (0).to_bytes(COL_TILE_WIDTH//8)
                machine_code.append(instr)
            
            case "SYNC_PE_ROW":
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                sync_op = int(pe_opcodes[operands[1]]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                row_idx = int(operands[2]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = int(0).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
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
            case "CLEAR_PE":
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes((CONFIG["INST_WIDTH"]-OPCODE_WIDTH)//8, byteorder="big")
                machine_code.append(instr)

            case "END" : 
                instr = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                instr += op_code + (0).to_bytes((CONFIG["INST_WIDTH"]-OPCODE_WIDTH)//8, byteorder="big")
                machine_code.append(instr)

    final_payload = b"".join(machine_code)
    
    #Pad the file to match the AXI bus width (64 bytes), so the final instruction is always read and not turned into junk
    bytes_per_beat = CONFIG["BUS_WIDTH"] // 8
    remainder = len(final_payload) % bytes_per_beat

    if remainder != 0:
        padding_needed = bytes_per_beat - remainder
        final_payload += b'\x00' * padding_needed

    length = len(final_payload)
    with open("instruction_count.bin", "w+") as f:
        f.write(str(len(machine_code)))
    for code in machine_code:
        assert len(code) == 16, f"Machinecode length does not match. Expected: 128, Got: {len(code)}"
    print("Payload length in bytes: ", length, f"{True if not length % 16 else False}")
    print("Expected payload length: ", len(machine_code)*16)
    with open("output.bin", "wb") as f:
        f.write(final_payload)
    ts2 = time.time()
    print(f"Finished. Compile time: {(ts2-ts1)*1000} ms.")