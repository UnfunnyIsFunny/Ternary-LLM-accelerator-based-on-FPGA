import sys
import time, datetime
import math
import yaml
# to-do: add zero padding for matrices which do not fit the shape expected by FPGA.


if __name__ == "__main__":
    if sys.argv[1] == 'sim':
        with open("tools/config/sim_config.yaml", "r") as f:
            yaml_config = yaml.safe_load(f)
    else:
        with open("tools/config/config.yaml", "r") as f:
            yaml_config = yaml.safe_load(f)
    


    CONFIG = yaml_config["config"]
    PATH = yaml_config["path"]
    OP_CODES = yaml_config["opcodes"]
    PE_OP_CODES = yaml_config["pe_opcodes"]

    #compile to instructions
    #CONFIG["YdataBits"] = CONFIG["XdataBits"] + CONFIG["WdataBits"]
    CONFIG['INST_WIDTH'] = CONFIG['OPCODE_WIDTH'] + CONFIG['HBM_ADDR_WIDTH'] + CONFIG['PE_ADDR_WIDTH'] + CONFIG['ROW_IDX_WIDTH'] + CONFIG['COL_IDX_WIDTH'] + CONFIG['ROW_TILE_WIDTH'] + CONFIG['COL_TILE_WIDTH']
    CONFIG['X_TILE_SIZE'] = CONFIG['M_TILE'] * CONFIG['K_TILE'] * CONFIG['XdataBits']
    CONFIG['W_TILE_SIZE'] = CONFIG['K_TILE'] * CONFIG['N_TILE'] * CONFIG['WdataBits']
    CONFIG['Y_TILE_SIZE'] = CONFIG['M_TILE'] * CONFIG['N_TILE'] * CONFIG['YdataBits']
    CONFIG['BEATS_PER_TILE_X'] = math.ceil(CONFIG['X_TILE_SIZE'] /  CONFIG["BUS_WIDTH"])
    CONFIG['BEATS_PER_TILE_W'] = math.ceil(CONFIG['W_TILE_SIZE'] /  CONFIG["BUS_WIDTH"])
    CONFIG['BEATS_PER_TILE_Y'] = math.ceil(CONFIG['Y_TILE_SIZE'] /  CONFIG["BUS_WIDTH"])
    CONFIG['NUM_TILES_Y'] = CONFIG['NUM_PE']
    CONFIG['AXI_DATA_SIZE'] = 'log2Up(512/8)'
    CONFIG['BYTES_PER_BEAT'] = 64 
    CONFIG['axiConfig'] = f"""Axi4Config(
            addressWidth = {CONFIG['addressWidth']},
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
        )"""
    assert CONFIG["NUM_TILES"] >= CONFIG["NUM_PE"]**2, "Error: NUM_TILES (number of tiles PP Buffer stores) should be at least the size of the whole PE grid."

    with open("tools/output/instruction_count.txt", "r") as f:
        num = f.read()
        CONFIG['INST_COUNT'] = 16384#int(num) # this should be large enough to hold most workloads 
    
    config_txt = "package gemmacc\nimport spinal.core._\nimport spinal.lib.bus.amba4.axi._\n"
    config_txt += "trait SystemConfig{"
    for key, value in CONFIG.items():
        if isinstance(value, str):
            config_txt += f"\n\tval {key} = {value}"
        else:
            config_txt += f"\n\tval {key} = {value}"
    config_txt += "\n}\n"
    config_txt += "trait OpCodes{"
    for key, value in OP_CODES.items():
        if isinstance(value, str):
            config_txt += f"\n\tval {key} = {value}"
        else:
            config_txt += f"\n\tval {key} = {value}"
    config_txt += "\n}\n"

    config_txt += "trait PeOpCodes{"
    for key, value in PE_OP_CODES.items():
        if isinstance(value, str):
            config_txt += f"\n\tval {key} = {value}"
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




