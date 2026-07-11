from pyJoules.energy_meter import measure_energy
from pyJoules.handler.csv_handler import CSVHandler
import torch
import time

csv_handler = CSVHandler('power_results.csv')

torch.set_num_threads(16)

# Tiny matrices (fit easily in L1/L2 cache)
A = torch.randn(512, 512)
B = torch.randn(512, 512)

print("Starting CPU Burner...")
# Massive amount of compute
@measure_energy(handler=csv_handler)
def benchmark_packed():
    for _ in range(10000):
        C = torch.matmul(A, B)

benchmark_packed()
csv_handler.save_data()
print("Done.")