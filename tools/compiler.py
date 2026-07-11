import sys
import time
import math
import yaml

def bytes_to_bit(by, n):
    bi = "{:0{l}b}".format(int.from_bytes(by, byteorder='big'), l=len(by) * 8)[:n]
    return ' '.join([bi[i:i + 8] for i in range(0, len(bi), 8)])

if __name__ == "__main__":
    if sys.argv[1] == 'sim':
        with open("tools/config/sim_config.yaml", "r") as f:
            yaml_config = yaml.safe_load(f)
    else:
        with open("tools/config/config.yaml", "r") as f:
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

    M_TILE = CONFIG["M_TILE"]
    K_TILE = CONFIG["K_TILE"]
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

    ts1 = time.time()
    CONFIG['INST_WIDTH'] = CONFIG['OPCODE_WIDTH'] + CONFIG['HBM_ADDR_WIDTH'] + CONFIG['PE_ADDR_WIDTH'] + CONFIG['ROW_IDX_WIDTH'] + CONFIG['COL_IDX_WIDTH'] + CONFIG['ROW_TILE_WIDTH'] + CONFIG['COL_TILE_WIDTH']

    if len(sys.argv) > 2:
        M = int(sys.argv[2])
        N = int(sys.argv[3])
        K = int(sys.argv[4])
    
    HBM_BASE_ADDR_X = 0
    HBM_BASE_ADDR_W = 0
    HBM_BASE_ADDR_Y = 0

    instrs_txt = []    
    M_TILES = M // M_TILE
    N_TILES = N // N_TILE
    K_TILES = K // K_TILE
    
    # ADDED V_W_BASE to track the dense 1D macro-block array!
    variable_name_to_index = {'V_M':0, 'C_M': 1, 'V_N': 2, 'C_N': 3, 'V_X_COL':4, 'V_W_COL':5, 'V_X_ROW':6, 'V_W_ROW' : 7, 'V_Y_COL': 8, 'V_Y_ROW': 9, 'V_W_BASE': 10}
    
    instrs_txt.append(f"ASSIGN V_M 0") 
    instrs_txt.append(f"ASSIGN C_M {M_TILES}")
    instrs_txt.append("LABEL LOOP_M")

    n_iterations = N_TILES // UNROLL_FACTOR 
    instrs_txt.append(f"ASSIGN V_N 0")
    instrs_txt.append(f"ASSIGN C_N {n_iterations}")
    instrs_txt.append(f"ASSIGN V_W_BASE 0") # Initialize dense W pointer
    instrs_txt.append("LABEL LOOP_N")

    k_steps = list(range(0, K_TILES, UNROLL_FACTOR))
    ping_write = False 
    ping_read = True
    
    total_w_tiles = UNROLL_FACTOR * UNROLL_FACTOR

    if k_steps:
        first_k = k_steps[0]
        # Load X Matrix (Single-Channel sequential load)
        for pe in range(UNROLL_FACTOR):
            tile_addr_pp = PING_BASE_ADDR_X + pe
            instrs_txt.append(f"ASSIGN V_X_COL {first_k + pe}")
            instrs_txt.append(f"LOAD_PP {HBM_BASE_ADDR_X} {tile_addr_pp} V_M V_X_COL X")
        
        # Load W Matrix: Linear 1D Base + Offset
        instrs_txt.append(f"ASSIGN V_W_ROW 0") # Forces TopLevel to multiply by 0
        instrs_txt.append(f"COPY V_W_COL V_W_BASE")
        if first_k > 0:
            instrs_txt.append(f"ADD V_W_COL {first_k * UNROLL_FACTOR}")
            
        instrs_txt.append(f"LOAD_TILES {total_w_tiles} V_W_ROW V_W_COL W")
        
    for i, current_k in enumerate(k_steps):
        PP_BUF_BASE_ADDR_X_WRITE = PING_BASE_ADDR_X if ping_write else PONG_BASE_ADDR_X
        PP_BUF_BASE_ADDR_X_READ = PING_BASE_ADDR_X if ping_read else PONG_BASE_ADDR_X
        
        ping_read = not ping_read
        
        # W Address is always 0 because the new BRAM banks handle ping-pong inherently
        instrs_txt.append(f"DISTRIBUTE_AND_SYNC_ALL {PP_BUF_BASE_ADDR_X_READ} 0")

        if i + 1 < len(k_steps):
            next_k = k_steps[i + 1]
            
            # Load X Matrix (Pong path)
            for pe in range(UNROLL_FACTOR):
                tile_addr_pp = PP_BUF_BASE_ADDR_X_WRITE + pe
                instrs_txt.append(f"ASSIGN V_X_COL {next_k + pe}")
                instrs_txt.append(f"LOAD_PP {HBM_BASE_ADDR_X} {tile_addr_pp} V_M V_X_COL X")
            
            # Load W Matrix: Linear 1D Base + Offset
            instrs_txt.append(f"ASSIGN V_W_ROW 0") 
            instrs_txt.append(f"COPY V_W_COL V_W_BASE")
            if next_k > 0:
                instrs_txt.append(f"ADD V_W_COL {next_k * UNROLL_FACTOR}")
                
            instrs_txt.append(f"LOAD_TILES {total_w_tiles} V_W_ROW V_W_COL W")
                    
        ping_write = not ping_write
        
        instrs_txt.append(f"WAIT_FINISHED_ALL")
        
    instrs_txt.append(f"SEND_TO_ACC_ALL")
    instrs_txt.append(f"WAIT_ACC_ALL")
    
    # Readback
    for row in range(PE_ROWS):
        #instrs_txt.append(f"GET_FROM_PE {PE_COLS-1} {row} {PP_BASE_ADDR_Y+row}")
        instrs_txt.append(f"GET_FROM_PE {row} {PE_COLS-1} {PP_BASE_ADDR_Y+row}")
        # dummy instruction
        instrs_txt.append(f"GET_FROM_PE {row} {PE_COLS-1} {PP_BASE_ADDR_Y+row}")
        instrs_txt.append(f"COPY V_Y_COL V_N")
        if row > 0:
            instrs_txt.append(f"ADD V_Y_COL {row}")
        instrs_txt.append(f"STORE_PP {HBM_BASE_ADDR_Y} {PP_BASE_ADDR_Y+row} V_M V_Y_COL Y")
        
    instrs_txt.append("CLEAR_PE")
    instrs_txt.append(f"ADD V_N {UNROLL_FACTOR}")
    
    # Advance the W Base pointer by K_TILES * UNROLL_FACTOR tiles to jump to the next N-row of macro-blocks
    instrs_txt.append(f"ADD V_W_BASE {UNROLL_FACTOR * K_TILES}") 
    
    instrs_txt.append(f"LOOP LOOP_N C_N") 
    instrs_txt.append(f"ADD V_M 1")
    instrs_txt.append(f"LOOP LOOP_M C_M") 
    instrs_txt.append("END")

    with open("tools/output/instructions.asm", "w+") as f:
        for instr in instrs_txt:
            f.write(instr+"\n") 
        print("Done writing instructions to file..")   
    
    labels = {}
    clean_instrs = []
    pc = 0
    for instr in instrs_txt:
        operands = instr.split(" ")
        if operands[0] == "LABEL":
            labels[operands[1]] = pc
        else:
            clean_instrs.append(instr)
            pc += 1

    def parse_val(val_str):
        try:
            return int(val_str)
        except ValueError:
            return variable_name_to_index[val_str]

    machine_code = []
    for instr in clean_instrs:
        operands = instr.split(" ")
        op = operands[0]
        match op:
            case "ASSIGN" | "ADD" | "COPY":
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                var_idx = parse_val(operands[1]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                val = parse_val(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                padding = (0).to_bytes((ROW_IDX_WIDTH + COL_IDX_WIDTH + ROW_TILE_WIDTH + COL_TILE_WIDTH)//8, byteorder="big")
                instr_bytes += op_code + var_idx + val + padding
                machine_code.append(instr_bytes)

            case "LOOP":
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                target_pc = labels[operands[1]].to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                counter_idx = parse_val(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                padding = (0).to_bytes((ROW_IDX_WIDTH + COL_IDX_WIDTH + ROW_TILE_WIDTH + COL_TILE_WIDTH)//8, byteorder="big")
                instr_bytes += op_code + target_pc + counter_idx + padding
                machine_code.append(instr_bytes)

            case "LOAD_PP" | "STORE_PP":
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                tile_addr_hbm = (int(operands[1]) >> 8).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                tile_addr_pp = int(operands[2]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                m = parse_val(operands[3]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                k = parse_val(operands[4]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                m_tile = mode_codes[operands[5]].to_bytes(ROW_TILE_WIDTH//8, byteorder="big")
                n_tile = int(0).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                instr_bytes += op_code + tile_addr_hbm + tile_addr_pp + m + k + m_tile + n_tile
                machine_code.append(instr_bytes)

            case "LOAD_TILES":
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                total_tiles = int(operands[1]).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big")
                arg2_pad = (0).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                m = parse_val(operands[2]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                k = parse_val(operands[3]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                m_tile = mode_codes[operands[4]].to_bytes(ROW_TILE_WIDTH//8, byteorder="big")
                n_tile = int(0).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                
                instr_bytes += op_code + total_tiles + arg2_pad + m + k + m_tile + n_tile
                machine_code.append(instr_bytes)
            
            case "SEND_TO_PE" | "GET_FROM_PE": 
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                row_idx = parse_val(operands[1]).to_bytes(ROW_IDX_WIDTH//8, byteorder="big")
                col_idx = parse_val(operands[2]).to_bytes(COL_IDX_WIDTH//8, byteorder="big")
                if op == "SEND_TO_PE":
                    mode = int(mode_codes[operands[3]]).to_bytes((ROW_TILE_WIDTH//8), byteorder = "big")
                    tile_addr_pp = int(operands[4]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                    instr_bytes += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big") + tile_addr_pp + row_idx + col_idx + mode + (0).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                else:
                    tile_addr_pp = int(operands[3]).to_bytes(PE_ADDR_WIDTH//8, byteorder="big")
                    instr_bytes += op_code + (0).to_bytes(HBM_ADDR_WIDTH//8, byteorder="big") + tile_addr_pp + row_idx + col_idx + (0).to_bytes(ROW_TILE_WIDTH//8, byteorder="big") + (0).to_bytes(COL_TILE_WIDTH//8, byteorder="big")
                machine_code.append(instr_bytes)
            
            case "DISTRIBUTE_AND_SYNC_ALL":
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH // 8, byteorder="big")
                base_x = int(operands[1]).to_bytes(HBM_ADDR_WIDTH // 8, byteorder="big")
                base_w = int(operands[2]).to_bytes(PE_ADDR_WIDTH // 8, byteorder="big")
                padding = (0).to_bytes((ROW_IDX_WIDTH + COL_IDX_WIDTH + ROW_TILE_WIDTH + COL_TILE_WIDTH) // 8, byteorder="big")
                instr_bytes += op_code + base_x + base_w + padding
                machine_code.append(instr_bytes)

            case "WAIT_FINISHED_ALL" | "SEND_TO_ACC_ALL" | "WAIT_ACC_ALL" | "CLEAR_PE" | "END":
                instr_bytes = bytearray()
                op_code = opcodes[op].to_bytes(OPCODE_WIDTH//8, byteorder="big")
                instr_bytes += op_code + (0).to_bytes((CONFIG["INST_WIDTH"]-OPCODE_WIDTH)//8, byteorder="big")
                machine_code.append(instr_bytes)

    final_payload = b"".join(machine_code)
    bytes_per_beat = CONFIG["BUS_WIDTH"] // 8
    remainder = len(final_payload) % bytes_per_beat

    if remainder != 0:
        padding_needed = bytes_per_beat - remainder
        final_payload += b'\x00' * padding_needed

    with open("tools/output/instruction_count.txt", "w+") as f:
        f.write(str(len(machine_code)))
        
    for code in machine_code:
        assert len(code) == 16, f"Machinecode length does not match. Expected: 16, Got: {len(code)}"
        
    with open("tools/output/output.bin", "wb") as f:
        f.write(final_payload)
        
    ts2 = time.time()
    print(f"Finished. Compile time: {(ts2-ts1)*1000} ms.")