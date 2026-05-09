import os, sys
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
    "END" : int('1011', 2)
} # add end instruction that leads back to idle state
# register for instruction length 
pe_opcodes = {"MUL" : 1}

mode_codes = {"X" : 1, "W" : 2}

OPCODE_WIDTH = 8 #python byte alligned
HBM_ADDR_WIDTH = 40 # use software to make it 8 bit aligned, then only require 40 bits
ROW_IDX_WIDTH = 16
ROW_TILE_WIDTH = 8
COL_IDX_WIDTH = 16
COL_TILE_WIDTH = 8
PE_ADDR_WIDTH = 32
MODE = 8

instr_width = OPCODE_WIDTH + HBM_ADDR_WIDTH + ROW_IDX_WIDTH + COL_IDX_WIDTH + PE_ADDR_WIDTH

# for sync to PE, we use the hbm_addr slot for the opcode
if __name__ == "__main__":
    sys.argv[1]
    with open("instructions.asm", "r") as f:
        machine_code = []
        for instr in f:
            print(instr)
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
                    
        final_payload = b"".join(machine_code)

        with open("output.bin", "wb") as f:
            f.write(final_payload)