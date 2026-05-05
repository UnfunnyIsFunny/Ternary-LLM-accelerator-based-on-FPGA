"""Configuration constants for gemacc simulation.
"""

PATH = "/home/Chris/Documents/Bachelor Thesis/Custom_Code/hw/spinal/fpga_accelerator/gemacc/src/sim/seq"

CONFIG = {
	'OPCODE_WIDTH': 8,  # python byte aligned
	'HBM_ADDR_WIDTH': 48,
	'ROW_IDX_WIDTH': 16,
	'ROW_TILE_WIDTH': 8,
	'COL_IDX_WIDTH': 16,
	'COL_TILE_WIDTH': 8,
	'PE_ADDR_WIDTH': 32,
	'K_TILE': 4,
	'N_TILE': 4,
	'M_TILE': 4,
	'NUM_PE': 4,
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
}
CONFIG['INST_WIDTH'] = CONFIG['OPCODE_WIDTH'] + CONFIG['HBM_ADDR_WIDTH'] + CONFIG['PE_ADDR_WIDTH'] + CONFIG['ROW_IDX_WIDTH'] + CONFIG['COL_IDX_WIDTH'] + CONFIG['ROW_TILE_WIDTH'] + CONFIG['COL_TILE_WIDTH']

if __name__ == "__main__":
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




