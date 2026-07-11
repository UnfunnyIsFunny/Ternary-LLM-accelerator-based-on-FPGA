import torch
import time

from pyJoules.energy_meter import measure_energy
from pyJoules.handler.csv_handler import CSVHandler
import torch
import time

csv_handler = CSVHandler('power_results.csv')

# Configuration
M, N, K = 256, 14336, 4096
ITERATIONS = 2
CORES = 16 # Set this to CPU core count

torch.set_num_threads(CORES)
print(f"Benchmarking M={M}, N={N}, K={K} on PyTorch ({CORES} Threads)...\n")


A = torch.randint(-128, 127, (M, K), dtype=torch.int32)
B_baseline = torch.randint(-128, 127, (K, N), dtype=torch.int32)

# Warmup
_ = torch.matmul(A, B_baseline)

start = time.perf_counter_ns()
for _ in range(ITERATIONS):
    C = torch.matmul(A, B_baseline)
end = time.perf_counter_ns()
time_baseline = (end - start) / ITERATIONS / 1_000_000
print(f"1. PyTorch Native Baseline: {time_baseline:.2f} ms")



# We pack four 2-bit weights into a single uint8. (K is divided by 4)
B_packed = torch.randint(0, 255, (K // 4, N), dtype=torch.uint8)

# Warmup
_ = torch.matmul(A, B_baseline) 

start = time.perf_counter_ns()
@measure_energy(handler=csv_handler)
def benchmark_packed(A, B_packed, iterations=2):
    for _ in range(iterations):
        b0 = (B_packed & 0b00000011).to(torch.int32) - 2
        b1 = ((B_packed & 0b00001100) >> 2).to(torch.int32) - 2
        b2 = ((B_packed & 0b00110000) >> 4).to(torch.int32) - 2
        b3 = ((B_packed & 0b11000000) >> 6).to(torch.int32) - 2
        B_reconstructed = torch.cat((b0, b1, b2, b3), dim=0)
        C = torch.matmul(A, B_reconstructed)

benchmark_packed(A, B_packed)
csv_handler.save_data()
end = time.perf_counter_ns()
time_packed = (end - start) / ITERATIONS / 1_000_000

print(f"2. PyTorch 2-Bit Packed (Unpack + Matmul): {time_packed:.2f} ms")
print(f"   -> Hardware Penalty: {time_packed / time_baseline:.1f}x SLOWER than the baseline!")