import sys

LOAD_PP = int('001', 2)
STORE_PP = int('010', 2)
SEND_TO_PE = int('011', 2)
SEND_TO_PE_COL = int('100', 2)
SEND_TO_PE_ROW = int('101', 2) 
GET_FROM_PE = int('110', 2)
SYNC_PE = int('111', 2)
WAIT_FINISHED = int('1000', 2)
SEND_TO_ACC = int('1001', 2)
WAIT_ACC = int('1010', 2)

OPCODE_WIDTH = 5
HBM_ADDR_WIDTH = 40 #HBM adddress is 48 bits, however the first 20 bits are always 0, meaning we truncate to 
                    #40 bits to have 128 bit instruction size
ROW_IDX_WIDTH = 16
COL_IDX_WIDTH = 16
PE_ADDR_WIDTH = 32


# use all these to generate config scala file
K_TILE = 4
N_TILE = 4
M_TILE = 4  
X_WIDTH = 8 #8bit fp
W_WIDTH = 3 #ternary
NUM_PE = (2,2) # PE array
N = 16
K = 16
M = 16
assert M % M_TILE == 0 and N % N_TILE == 0 and K % K_TILE == 0, "M, N, K must be divisible by their tile sizes"
UNROLL_FACTOR = 2
PE_ROWS, PE_COLS = NUM_PE


PP_SIZE = 1000000 # ping pong buffer size in bits, ideally have it fit tiles for all PE
PP_BASE_ADDR_W = 0
PP_BASE_ADDR_X = 0
PP_BASE_ADDR_Y = 0

 # 0: output stationary, 1: weight stationary, 2: activation stationary
if __name__ == "__main__":
    MODE = sys.argv[1]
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

    with open("instructions.asm", "w+") as f:
        for instr in instrs_txt:
            f.write(instr+"\n")    
                        

    print(coords_x)
    print("")
    print(coords_w)

# for now, activation stationary


# fetch tiles from HBM and fill ping pong buffer once








