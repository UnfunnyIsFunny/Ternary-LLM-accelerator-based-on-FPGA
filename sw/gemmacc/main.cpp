#include <iostream>
#include <cassert>
#include <cstdint>
#include <cstdlib>
#include <stdexcept>
#include <chrono>
#include <vector>
#include <fstream>
#include <unistd.h>
#include <cstring>

// Coyote-specific includes
#include "coyote/cThread.hpp"
using namespace coyote;

// Default vFPGA to assign cThreads to
#define DEFAULT_VFPGA_ID 0

// Hardware Architecture Tile Definitions
#define M_TILE 8
#define N_TILE 32
#define K_TILE 8

// ---------------------------------------------------------
// CSR Register Map (Matched to TopLevel AXI-Lite Addresses)
// Coyote setCSR(value, idx) writes to BAR0 + (idx * 8)
// ---------------------------------------------------------
#define CSR_CONTROL    0 // 0x00
#define CSR_ADDR_X     2 // 0x10
#define CSR_ADDR_W     3 // 0x18
#define CSR_ADDR_Y     4 // 0x20
#define CSR_ADDR_INST  5 // 0x28

// Updated 64-bit Dimension Registers
#define CSR_M          6 // 0x30 
#define CSR_N          7 // 0x38 
#define CSR_K          8 // 0x40

// Updated 64-bit Debug Registers
#define CSR_DEBUG_PC          9  // 0x48
#define CSR_DEBUG_INSTR_BEATS 10 // 0x50
#define CSR_DEBUG_LOAD_CMDS   11 // 0x58
#define CSR_DEBUG_LOAD_RSPS   12 // 0x60
#define CSR_DEBUG_FSM         13 // 0x68
#define CSR_INSTR_COUNT       14 // 0x70

// Output data type
typedef int16_t Y_TYPE; 

// Generates 8-bit Input Matrix X
void generateX(int8_t *X, int M, int K) {
    for (size_t i = 0; i < M; ++i) {
        for (size_t j = 0; j < K; ++j) {
            X[i*K + j] = (i==j) ? 1 : 0; 
        }
    }
}

// creates quantized W arrays for W bitwidths smaller than 8 
void generateW_quantized(uint8_t*W, uint8_t*compare_W, int K, int N, uint quantization) {
    // generate quantized W as input for fpga
    if(quantization >= 8){
        std::cerr << "\n Quantization should be smaller than 8 bits, otherwise use generate W function.";
    }

    uint weights_per_byte = ((uint) sizeof(int8_t))*8 / quantization;
    uint8_t quant_max_int = ((1 << quantization) -1);
    
    for (size_t i = 0; i < K; ++i) {
        for (size_t j = 0; j < N; j++) {
            compare_W[i*N + j] = j % quant_max_int;
        }
    }

    size_t rounded_total_bytes = (quantization*K*N+8-1) /8;
    // std::cout << "\nrounded_total_bytes: " << rounded_total_bytes << '\n';
    size_t col_idx = 0;
    
    for(size_t byte = 0; byte < rounded_total_bytes; ++byte){
        uint8_t value = 0;
        for (size_t curr_weight = 0; curr_weight < weights_per_byte; ++curr_weight){
            uint8_t curr_weight_value = (col_idx) % quant_max_int; 
            col_idx = (col_idx + 1) % N;

            value |= (curr_weight_value << (curr_weight*quantization));
        }
        W[byte] = value;
    }
} 

// Flattens a standard Row-Major matrix into contiguous Tiles (e.g. 8x8 blocks)
template <typename T>
void tile_matrix(const T* src, T* dst, int rows, int cols, int tile_rows, int tile_cols) {
    int r_tiles = (rows + tile_rows - 1) / tile_rows;
    int c_tiles = (cols + tile_cols - 1) / tile_cols;
    int dst_idx = 0;

    for (int r_t = 0; r_t < r_tiles; ++r_t) {
        for (int c_t = 0; c_t < c_tiles; ++c_t) {
            for (int i = 0; i < tile_rows; ++i) {
                for (int j = 0; j < tile_cols; ++j) {
                    int global_r = r_t * tile_rows + i;
                    int global_c = c_t * tile_cols + j;
                    
                    if (global_r < rows && global_c < cols) {
                        dst[dst_idx] = src[global_r * cols + global_c];
                    } else {
                        dst[dst_idx] = 0; // Zero-pad out of bounds elements safely
                    }
                    dst_idx++;
                }
            }
        }
    }
}

// Reconstructs a Tiled matrix back into standard Row-Major format
template <typename T>
void untile_matrix(const T* src, T* dst, int rows, int cols, int tile_rows, int tile_cols) {
    int r_tiles = (rows + tile_rows - 1) / tile_rows;
    int c_tiles = (cols + tile_cols - 1) / tile_cols;
    int src_idx = 0;

    for (int r_t = 0; r_t < r_tiles; ++r_t) {
        for (int c_t = 0; c_t < c_tiles; ++c_t) {
            for (int i = 0; i < tile_rows; ++i) {
                for (int j = 0; j < tile_cols; ++j) {
                    int global_r = r_t * tile_rows + i;
                    int global_c = c_t * tile_cols + j;
                    
                    if (global_r < rows && global_c < cols) {
                        dst[global_r * cols + global_c] = src[src_idx];
                    }
                    src_idx++;
                }
            }
        }
    }
}



// Flattens a row-major, sub-byte quantized matrix into contiguous packed tiles
void tile_matrix_quantized(const uint8_t* src, uint8_t* dst, 
                           int rows, int cols, 
                           int tile_rows, int tile_cols, 
                           uint quantization) {
    
    // Ensure quantization is a clean divisor of a byte
    if (quantization == 0 || quantization > 8 || (8 % quantization != 0)) {
        throw std::invalid_argument("Quantization must divide 8 evenly (1, 2, 4, 8).");
    }

    int r_tiles = (rows + tile_rows - 1) / tile_rows;
    int c_tiles = (cols + tile_cols - 1) / tile_cols;
    
    uint weights_per_byte = 8 / quantization;
    uint8_t mask = (1 << quantization) - 1;
    
    size_t dst_byte_idx = 0;
    int dst_shift = 0;
    
    // Iterate through the exact sequence the hardware expects (Block-Linear)
    for (int r_t = 0; r_t < r_tiles; ++r_t) {
        for (int c_t = 0; c_t < c_tiles; ++c_t) {
            for (int i = 0; i < tile_rows; ++i) {
                for (int j = 0; j < tile_cols; ++j) {
                    
                    int global_r = r_t * tile_rows + i;
                    int global_c = c_t * tile_cols + j;
                    
                    uint8_t val = 0; // Default to 0 for out-of-bounds padding
                    
                    // If within matrix bounds, extract the specific bits from the packed source
                    if (global_r < rows && global_c < cols) {
                        size_t src_idx = global_r * cols + global_c;
                        size_t src_byte = src_idx / weights_per_byte;
                        int src_shift = (src_idx % weights_per_byte) * quantization;
                        
                        val = (src[src_byte] >> src_shift) & mask;
                    }
                    
                    // Initialize the new destination byte if we are at the start of it
                    if (dst_shift == 0) {
                        dst[dst_byte_idx] = 0; 
                    }
                    
                    // Pack the extracted value into the destination byte
                    dst[dst_byte_idx] |= (val << dst_shift);
                    
                    // Advance our bit tracker
                    dst_shift += quantization;
                    if (dst_shift >= 8) {
                        dst_shift = 0;
                        dst_byte_idx++;
                    }
                }
            }
        }
    }
}

// Reconstructs a packed, tiled matrix back into an unpacked, standard Row-Major format
void untile_matrix_quantized_to_unpacked(const uint8_t* src_packed, uint8_t* dst_unpacked, 
                                         int rows, int cols, 
                                         int tile_rows, int tile_cols, 
                                         uint quantization) {
    
    int r_tiles = (rows + tile_rows - 1) / tile_rows;
    int c_tiles = (cols + tile_cols - 1) / tile_cols;
    
    uint8_t mask = (1 << quantization) - 1;
    
    size_t src_byte_idx = 0;
    int src_shift = 0;
    
    // Iterate through the exact sequence the hardware uses (Block-Linear)
    for (int r_t = 0; r_t < r_tiles; ++r_t) {
        for (int c_t = 0; c_t < c_tiles; ++c_t) {
            for (int i = 0; i < tile_rows; ++i) {
                for (int j = 0; j < tile_cols; ++j) {
                    
                    int global_r = r_t * tile_rows + i;
                    int global_c = c_t * tile_cols + j;
                    
                    // Extract the specific bit-value from the packed tiled source
                    uint8_t val = (src_packed[src_byte_idx] >> src_shift) & mask;
                    
                    // If within actual matrix bounds, write it to the standard row-major array
                    if (global_r < rows && global_c < cols) {
                        size_t dst_idx = global_r * cols + global_c;
                        dst_unpacked[dst_idx] = val;
                    }
                    
                    // Advance our bit tracker
                    src_shift += quantization;
                    if (src_shift >= 8) {
                        src_shift = 0;
                        src_byte_idx++;
                    }
                }
            }
        }
    }
}

// Verify output
bool assertOutput(const Y_TYPE *arr1, const Y_TYPE *arr2, size_t size) {
    int errors = 0;
    for (size_t i = 0; i < size; ++i) {
        if (arr1[i] != arr2[i]) {
            std::cerr << "Mismatch at index " << i << ": Expected "
                      << arr1[i] << " != FPGA " << arr2[i] << std::endl;
            errors++;
            if(errors > 10) {
                std::cerr << "Too many errors, aborting verification." << std::endl;
                return false;
            }
        }
    }
    return errors == 0;
}

// Naive Standard GEMM
Y_TYPE *naiveGEMM(int M, int N, int K, const int8_t *X, const int8_t *W) {
    Y_TYPE *Y = (Y_TYPE *)malloc(M * N * sizeof(Y_TYPE));
    for (int m = 0; m < M; ++m) {
        for (int n = 0; n < N; ++n) {
            Y_TYPE sum = 0;
            for (int k = 0; k < K; ++k) {
                sum += X[m * K + k] * W[k * N + n];
            }
            Y[m * N + n] = sum;
        }
    }
    return Y;
}

// --- Helper Functions for Debugging ---
bool checkNonZero(const void* ptr, size_t size, const std::string& name) {
    const uint8_t* byte_ptr = static_cast<const uint8_t*>(ptr);
    size_t non_zero_count = 0;
    for(size_t i = 0; i < size; i++) {
        if (byte_ptr[i] != 0) non_zero_count++;
    }
    std::cout << "[Data Check] Buffer '" << name << "' has " 
              << non_zero_count << "/" << size << " non-zero bytes." << std::endl;
    return non_zero_count > 0;
}

void print_fpga_status(cThread *coyote_thread, const std::string& label) {
    uint32_t pc        = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_PC);
    uint32_t beats     = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_INSTR_BEATS);
    uint32_t load_cmds = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_LOAD_CMDS);
    uint32_t load_rsps = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_LOAD_RSPS);
    uint32_t fsm_state = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_FSM);
    uint32_t N =    (uint32_t)coyote_thread->getCSR(CSR_N);
    uint32_t M =    (uint32_t)coyote_thread->getCSR(CSR_M);
    uint32_t K =    (uint32_t)coyote_thread->getCSR(CSR_K);
    uint32_t INSTR_COUNT =    (uint32_t)coyote_thread->getCSR(CSR_INSTR_COUNT);

    std::cout << "[" << label << "] "
              << "PC: " << pc
              << " | Beats: " << beats
              << " | LdCmds: " << load_cmds
              << " | LdRsps: " << load_rsps
              << " | N: " << N
              << " | M: " << M
              << " | K: " << K
              << " | INSTR_COUNT: " << INSTR_COUNT
              << " | FSM State: 0x" << std::hex << fsm_state << std::dec << std::endl;
}

// Run individual GEMM test
bool run_test(cThread *coyote_thread, int M, int N, int K) {
    std::cout << "\n=== Running Testcase: M=" << M << ", N=" << N << ", K=" << K << " ===" << std::endl;

    // Fixed Quantization setup
    const uint quantization = 2; // 2 bits per weight

    // 1. Determine Tile Grid Dimensions
    int M_TILES = (M + M_TILE - 1) / M_TILE;
    int N_TILES = (N + N_TILE - 1) / N_TILE;
    int K_TILES = (K + K_TILE - 1) / K_TILE;

    // 2. Calculate Matrix Footprints
    size_t size_X_tiled = M_TILES * K_TILES * M_TILE * K_TILE * sizeof(int8_t);
    size_t size_Y_tiled = M_TILES * N_TILES * M_TILE * N_TILE * sizeof(Y_TYPE);
    
    // Calculate total elements to tile in W, then compress for quantization
    size_t total_W_elements = K_TILES * N_TILES * K_TILE * N_TILE;
    size_t alloc_W = (quantization * total_W_elements + 7) / 8; // Compressed size
    size_t alloc_X = size_X_tiled;
    size_t alloc_Y = size_Y_tiled;

    // Allocate FPGA Memory using the sizes
    int8_t *X = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_X});
    uint8_t *W = (uint8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_W});
    Y_TYPE *Y = (Y_TYPE *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_Y});

    if (!X || !Y || !W) throw std::runtime_error("Failed to allocate Coyote matrix memory");

    // 0 out everything
    memset(X, 0, alloc_X);
    memset(W, 0, alloc_W);
    memset(Y, 0, alloc_Y);

    // 3. Generate CPU Row-Major Source Data
    std::vector<int8_t> X_rm(M * K);
    std::vector<uint8_t> W_rm_compare(K * N); // Unpacked weights for CPU verification
    
    // Byte footprint required for packed K x N matrix
    size_t packed_W_bytes = (quantization * K * N + 7) / 8;
    std::vector<uint8_t> W_packed(packed_W_bytes, 0);

    generateX(X_rm.data(), M, K);
    // Use the 2-bit quantized generation
    generateW_quantized(W_packed.data(), W_rm_compare.data(), K, N, quantization);

    // 4. Repack Row-Major Data into Block-Linear (Tiled) layout
    tile_matrix(X_rm.data(), X, M, K, M_TILE, K_TILE);
    
    std::cout << "Bit-wise tiling quantized weight matrix..." << std::endl;
    tile_matrix_quantized(W_packed.data(), W, K, N, K_TILE, N_TILE, quantization);
       
    // Use the custom bit-wise tiler for the quantized weight matrix
 

    // Read generated instructions into Memory dynamically
    std::ifstream inst_file("output.bin", std::ios::binary | std::ios::ate);
    if (!inst_file) throw std::runtime_error("Cannot open output.bin");
    std::streamsize actual_inst_size = inst_file.tellg();
    inst_file.seekg(0, std::ios::beg);
    
    // Dynamically pad the instruction size to prevent boundary faults
    size_t alloc_Inst = ((actual_inst_size + 4095) / 4096) * 4096 + 4096;
    uint8_t *Inst = (uint8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_Inst});
    if (!Inst) throw std::runtime_error("Failed to allocate Coyote instruction memory");
    memset(Inst, 0, alloc_Inst);

    inst_file.read((char*)Inst, actual_inst_size);
    inst_file.close();

    // Setup syncsg structs for Offloading. 
    syncSg sgX = {0};    sgX.addr = X;       sgX.len = (uint)alloc_X;
    syncSg sgW = {0};    sgW.addr = W;       sgW.len = (uint)alloc_W;
    syncSg sgInst = {0}; sgInst.addr = Inst; sgInst.len = (uint)alloc_Inst; 
    syncSg sgY = {0};    sgY.addr = Y;       sgY.len = (uint)alloc_Y;

    // OFFLOAD data to FPGA Memory
    std::cout << "Offloading data to FPGA..." << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgX);
    std::cout << "X offload done" << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgW);
    std::cout << "W offload done" << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgInst);
    std::cout << "Instruction offload done" << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgY); // Offload target buffer as well
    std::cout << "Y offload done" << std::endl;

    sleep(2);

    // Set Registers to point to hardware base addr
    coyote_thread->setCSR((uint64_t)X, CSR_ADDR_X);
    coyote_thread->setCSR((uint64_t)W, CSR_ADDR_W);
    coyote_thread->setCSR((uint64_t)Y, CSR_ADDR_Y);
    coyote_thread->setCSR((uint64_t)Inst, CSR_ADDR_INST);

    // Write M N K
    coyote_thread->setCSR((uint64_t)M, CSR_M);
    coyote_thread->setCSR((uint64_t)N, CSR_N);
    coyote_thread->setCSR((uint64_t)K, CSR_K);
    coyote_thread->setCSR((uint64_t)(actual_inst_size / 16), CSR_INSTR_COUNT);
    sleep(2);

    // Start measuring
    auto t_start = std::chrono::high_resolution_clock::now();
    
    // Pulse START signal
    coyote_thread->setCSR(1, CSR_CONTROL); 
    coyote_thread->setCSR(0, CSR_CONTROL);

    // Wait until Done
    auto start_done = std::chrono::high_resolution_clock::now();
    auto last_poll  = start_done;
    const auto timeout = std::chrono::seconds(40);
    bool test_success = true;
    
    while ((coyote_thread->getCSR(CSR_CONTROL) & 0x4) == 0) {
        auto now = std::chrono::high_resolution_clock::now();
        
        // Periodically poll the FPGA during execution (every 1s)
        if (std::chrono::duration_cast<std::chrono::seconds>(now - last_poll).count() >= 1) {
            last_poll = now;
        }

        if (now - start_done > timeout) {
            std::cerr << "\n========== FPGA HARDWARE HANG DETECTED ==========" << std::endl;
            print_fpga_status(coyote_thread, "TIMEOUT_CRASH");
            std::cerr << "=================================================\n" << std::endl;
            
            std::cout << "FPGA was stuck. Breaking loop quietly..." << std::endl;
            test_success = false;
            break;
        }
    }

    auto t_end = std::chrono::high_resolution_clock::now();
    int64_t duration_us = std::chrono::duration_cast<std::chrono::microseconds>(t_end - t_start).count();

    sleep(1);
    coyote_thread->setCSR(0, CSR_CONTROL); 
    
    if (test_success) {
        std::cout << "Hardware execution finished in " << duration_us << " us" << std::endl;

        // Calculate and Print GOPS
        double total_ops = 2.0 * M * N * K; 
        double duration_sec = duration_us / 1000000.0; 
        double gops = (total_ops / duration_sec) / 1e9;
        
        std::cout << "-----------------------------------------" << std::endl;
        std::cout << " Performance: " << gops << " GOPS" << std::endl;
        std::cout << "-----------------------------------------" << std::endl;

        // SYNC data back from FPGA Memory to CPU RAM
        std::cout << "Syncing results back to CPU..." << std::endl;
        coyote_thread->invoke(CoyoteOper::LOCAL_SYNC, sgY);
        
        // Brief sleep to ensure PCIe transfer completes 
        // (In production, replace with proper Coyote completion polling)
        sleep(1); 

        // 2. Reconstruct Tiled Y hardware buffer back into standard CPU Row-Major layout
        // Since Y is int16_t, the standard generic untile_matrix template works perfectly here.
        std::vector<Y_TYPE> Y_rm(M * N);
        untile_matrix(Y, Y_rm.data(), M, N, M_TILE, N_TILE);

        // 3. Compute the CPU Reference Output
        std::cout << "Calculating CPU reference (Naive GEMM)..." << std::endl;
        // Note: We use W_rm_compare (the UNPACKED weights) for the CPU calculation
        Y_TYPE *Y_Naive = naiveGEMM(M, N, K, X_rm.data(), (const int8_t*)W_rm_compare.data());
        
        // 4. Compare the untiled FPGA matrix against the CPU reference matrix
        std::cout << "Verifying against CPU calculation..." << std::endl;
        if(assertOutput(Y_Naive, Y_rm.data(), M * N)) {
            std::cout << "Verification Passed! Hardware and CPU matrices match perfectly." << std::endl;
        } else {
            std::cout << "Verification Failed! Mismatch detected." << std::endl;
            test_success = false;
        }
        
        free(Y_Naive);
    } else {
        std::cout << "Skipping LOCAL_SYNC and verification due to hardware timeout to prevent PCIe driver deadlock!" << std::endl;
    }
    
    std::cout << "Reset Hardware and Freeing Memory" << std::endl;

    // Free Memory
    coyote_thread->freeMem(X);
    coyote_thread->freeMem(W);
    coyote_thread->freeMem(Y);
    coyote_thread->freeMem(Inst);
    
    return test_success;
}

// Evaluation benchmark
void run_benchmark(cThread *coyote_thread) {
    std::cout << "=========================================" << std::endl;
    std::cout << "          STARTING BENCHMARK             " << std::endl;
    std::cout << "=========================================" << std::endl;

    run_test(coyote_thread, 512, 14336, 4096);

    std::cout << "\n=========================================" << std::endl;
    std::cout << "          BENCHMARK COMPLETE             " << std::endl;
    std::cout << "=========================================" << std::endl;
}

int main(int argc, char *argv[]) {
    std::unique_ptr<cThread> coyote_thread(new cThread(DEFAULT_VFPGA_ID, getpid(), 0));
    std::cout << "Coyote Thread created successfully." << std::endl;

    // Allows parsing M N K from command line, similar to your batch shell script
    if (argc >= 4) {
        int M = std::atoi(argv[1]);
        int N = std::atoi(argv[2]);
        int K = std::atoi(argv[3]);
        run_test(coyote_thread.get(), M, N, K);
    } else {
        // Fallback to default run
        run_benchmark(coyote_thread.get());
    }

    return EXIT_SUCCESS;
}