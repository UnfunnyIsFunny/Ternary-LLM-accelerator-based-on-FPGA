import numpy as np

# Load the FPGA's computed binary file (assuming Big-Endian 32-bit integers)
fpga_result = np.fromfile('fpga_computed_Y.bin', dtype='>i4')

# Reshape it back into your matrix dimensions
matrix_Y = fpga_result.reshape((8, 8))
print(matrix_Y)