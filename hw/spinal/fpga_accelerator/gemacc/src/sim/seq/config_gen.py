import sys
import time, datetime
import math
import yaml
# to-do: add zero padding for matrices which do not fit the shape expected by FPGA.

with open("config.yaml", "r") as f:
    yaml_config = yaml.safe_load(f)


CONFIG = yaml_config["config"]
PATH = yaml_config["path"]
if __name__ == "__main__":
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
    print(CONFIG)

    with open("instruction_count.bin", "r") as f:
        num = f.read()
        CONFIG['INST_COUNT'] = int(num)
    
    config_txt = "package gemacc.src.sim.seq\n import spinal.core._\n"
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




