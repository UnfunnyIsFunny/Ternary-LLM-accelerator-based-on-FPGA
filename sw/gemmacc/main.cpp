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

#define DEFAULT_VFPGA_ID 0

// Hardware Architecture Definitions
#define M_TILE 8
#define N_TILE 8
#define K_TILE 8
#define UNROLL_FACTOR 8 // Equivalent to NUM_PE

// CSR Register Map
#define CSR_CONTROL    0 // 0x00
#define CSR_ADDR_X     2 // 0x10
#define CSR_ADDR_W     3 // 0x18
#define CSR_ADDR_Y     4 // 0x20
#define CSR_ADDR_INST  5 // 0x28
#define CSR_M          6 // 0x30 
#define CSR_N          7 // 0x38 
#define CSR_K          8 // 0x40

#define CSR_DEBUG_PC          9  // 0x48
#define CSR_DEBUG_INSTR_BEATS 10 // 0x50
#define CSR_DEBUG_LOAD_CMDS   11 // 0x58
#define CSR_DEBUG_LOAD_RSPS   12 // 0x60
#define CSR_DEBUG_FSM         13 // 0x68
#define CSR_INSTR_COUNT       14 // 0x70

typedef int16_t Y_TYPE; 

// Generates 8-bit Input Matrix X
void generateX(int8_t *X, int M, int K) {
    for (size_t i = 0; i < M; ++i) {
        for (size_t j = 0; j < K; ++j) {
            X[i*K + j] = (i==j) ? 1 : 0; 
        }
    }
}

// Generates quantized W as input for fpga
void generateW_quantized(uint8_t*W, uint8_t*compare_W, int K, int N, uint quantization) {
    if(quantization > 8){
        std::cerr << "\n Quantization should be <= 8 bits.";
    }

    uint weights_per_byte = 8 / quantization;
    
    // Safely cap at 127 for 8-bit to avoid signed overflow in CPU verification
    uint8_t quant_max_int = (quantization == 8) ? 127 : ((1 << quantization) - 1);
    
    for (size_t i = 0; i < K; ++i) {
        for (size_t j = 0; j < N; j++) {
            compare_W[i*N + j] = j % (quant_max_int + 1);
        }
    }

    size_t rounded_total_bytes = (quantization*K*N+8-1) /8;
    size_t col_idx = 0;
    
    for(size_t byte = 0; byte < rounded_total_bytes; ++byte){
        uint8_t value = 0;
        for (size_t curr_weight = 0; curr_weight < weights_per_byte; ++curr_weight){
            uint8_t curr_weight_value = (col_idx) % (quant_max_int + 1); 
            col_idx = (col_idx + 1) % N;
            value |= (curr_weight_value << (curr_weight*quantization));
        }
        W[byte] = value;
    }
} 

// Standard Row-Major to Tile (Used for X)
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
                        dst[dst_idx] = 0; 
                    }
                    dst_idx++;
                }
            }
        }
    }
}

// Standard Tile to Row-Major (Used for Y)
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

// -------------------------------------------------------------------------------
// NEW MACRO-BLOCK TILER (Used for Parallel Multi-Channel W Loads)
// -------------------------------------------------------------------------------
void tile_matrix_quantized_macroblock(const uint8_t* src, uint8_t* dst, 
                                      int rows, int cols, 
                                      int tile_rows, int tile_cols, 
                                      int unroll_factor,
                                      uint quantization) {
    
    if (quantization == 0 || quantization > 8 || (8 % quantization != 0)) {
        throw std::invalid_argument("Quantization must divide 8 evenly.");
    }

    int r_macro = (rows + (tile_rows * unroll_factor) - 1) / (tile_rows * unroll_factor);
    int c_macro = (cols + (tile_cols * unroll_factor) - 1) / (tile_cols * unroll_factor);
    
    uint weights_per_byte = 8 / quantization;
    
    // Explicit mask to avoid shifting UB on 8 bits
    uint8_t mask = (quantization == 8) ? 0xFF : (1 << quantization) - 1;
    
    size_t dst_byte_idx = 0;
    int dst_shift = 0;
    
    for (int n_m = 0; n_m < c_macro; ++n_m) {
        for (int k_m = 0; k_m < r_macro; ++k_m) {
            for (int u = 0; u < unroll_factor; ++u) {
                for (int pe = 0; pe < unroll_factor; ++pe) {
                    for (int i = 0; i < tile_rows; ++i) {
                        for (int j = 0; j < tile_cols; ++j) {
                            
                            int global_k = (k_m * unroll_factor + pe) * tile_rows + i;
                            int global_n = (n_m * unroll_factor + u) * tile_cols + j;
                            
                            uint8_t val = 0; 
                            
                            if (global_k < rows && global_n < cols) {
                                size_t src_idx = global_k * cols + global_n;
                                size_t src_byte = src_idx / weights_per_byte;
                                int src_shift = (src_idx % weights_per_byte) * quantization;
                                val = (src[src_byte] >> src_shift) & mask;
                            }
                            
                            if (dst_shift == 0) {
                                dst[dst_byte_idx] = 0; 
                            }
                            
                            dst[dst_byte_idx] |= (val << dst_shift);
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
    }
}

bool assertOutput(const Y_TYPE *arr1, const Y_TYPE *arr2, size_t size) {
    int errors = 0;
    for (size_t i = 0; i < size; ++i) {
        if (arr1[i] != arr2[i]) {
            std::cerr << "Mismatch at index " << i << ": Expected "
                      << arr1[i] << " != FPGA " << arr2[i] << std::endl;
            errors++;
            if(errors > 10) return false;
        }
    }
    return errors == 0;
}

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

void print_fpga_status(cThread *coyote_thread, const std::string& label) {
    uint32_t pc        = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_PC);
    uint32_t fsm_state = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_FSM);
    uint32_t INSTR_COUNT = (uint32_t)coyote_thread->getCSR(CSR_INSTR_COUNT);
    std::cout << "[" << label << "] PC: " << pc << " | InstCount: " << INSTR_COUNT 
              << " | FSM State: 0x" << std::hex << fsm_state << std::dec << std::endl;
}

// Parameterized quantization in run_test
bool run_test(cThread *coyote_thread, int M, int N, int K, uint quantization) {
    std::cout << "\n=== Running Testcase: M=" << M << ", N=" << N << ", K=" << K 
              << " | Quantization=" << quantization << "-bit ===" << std::endl;

    int M_TILES = (M + M_TILE - 1) / M_TILE;
    int N_TILES = (N + N_TILE - 1) / N_TILE;
    int K_TILES = (K + K_TILE - 1) / K_TILE;

    int K_MACROS = (K + (K_TILE * UNROLL_FACTOR) - 1) / (K_TILE * UNROLL_FACTOR);
    int N_MACROS = (N + (N_TILE * UNROLL_FACTOR) - 1) / (N_TILE * UNROLL_FACTOR);

    size_t size_X_tiled = M_TILES * K_TILES * M_TILE * K_TILE * sizeof(int8_t);
    size_t size_Y_tiled = M_TILES * N_TILES * M_TILE * N_TILE * sizeof(Y_TYPE);
    
    size_t total_W_elements_padded = K_MACROS * N_MACROS * UNROLL_FACTOR * UNROLL_FACTOR * K_TILE * N_TILE;
    size_t alloc_W = (quantization * total_W_elements_padded + 7) / 8; 
    
    size_t alloc_X = size_X_tiled;
    size_t alloc_Y = size_Y_tiled;

    int8_t *X = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_X});
    uint8_t *W = (uint8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_W});
    Y_TYPE *Y = (Y_TYPE *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_Y});

    if (!X || !Y || !W) throw std::runtime_error("Failed to allocate Coyote matrix memory");

    memset(X, 0, alloc_X);
    memset(W, 0, alloc_W);
    memset(Y, 0, alloc_Y);

    std::vector<int8_t> X_rm(M * K);
    std::vector<uint8_t> W_rm_compare(K * N); 
    size_t packed_W_bytes = (quantization * K * N + 7) / 8;
    std::vector<uint8_t> W_packed(packed_W_bytes, 0);

    generateX(X_rm.data(), M, K);
    generateW_quantized(W_packed.data(), W_rm_compare.data(), K, N, quantization);

    tile_matrix(X_rm.data(), X, M, K, M_TILE, K_TILE);
    
    std::cout << "Bit-wise tiling weight matrix (Macro-Block Format)..." << std::endl;
    tile_matrix_quantized_macroblock(W_packed.data(), W, K, N, K_TILE, N_TILE, UNROLL_FACTOR, quantization);

    std::ifstream inst_file("output.bin", std::ios::binary | std::ios::ate);
    if (!inst_file) throw std::runtime_error("Cannot open output.bin");
    std::streamsize actual_inst_size = inst_file.tellg();
    inst_file.seekg(0, std::ios::beg);
    
    size_t alloc_Inst = ((actual_inst_size + 4095) / 4096) * 4096 + 4096;
    uint8_t *Inst = (uint8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_Inst});
    memset(Inst, 0, alloc_Inst);

    inst_file.read((char*)Inst, actual_inst_size);
    inst_file.close();

    syncSg sgX = {0};    sgX.addr = X;       sgX.len = (uint)alloc_X;
    syncSg sgW = {0};    sgW.addr = W;       sgW.len = (uint)alloc_W;
    syncSg sgInst = {0}; sgInst.addr = Inst; sgInst.len = (uint)alloc_Inst; 
    syncSg sgY = {0};    sgY.addr = Y;       sgY.len = (uint)alloc_Y;

    std::cout << "Offloading data to FPGA..." << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgX);
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgW);
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgInst);
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgY); 

    sleep(1);

    coyote_thread->setCSR((uint64_t)X, CSR_ADDR_X);
    coyote_thread->setCSR((uint64_t)W, CSR_ADDR_W);
    coyote_thread->setCSR((uint64_t)Y, CSR_ADDR_Y);
    coyote_thread->setCSR((uint64_t)Inst, CSR_ADDR_INST);

    coyote_thread->setCSR((uint64_t)M, CSR_M);
    coyote_thread->setCSR((uint64_t)N, CSR_N);
    coyote_thread->setCSR((uint64_t)K, CSR_K);
    coyote_thread->setCSR((uint64_t)(actual_inst_size / 16), CSR_INSTR_COUNT);
    sleep(1);

    auto t_start = std::chrono::high_resolution_clock::now();
    
    coyote_thread->setCSR(1, CSR_CONTROL); 
    coyote_thread->setCSR(0, CSR_CONTROL);

    auto start_done = std::chrono::high_resolution_clock::now();
    const auto timeout = std::chrono::seconds(40);
    bool test_success = true;
    
    while ((coyote_thread->getCSR(CSR_CONTROL) & 0x4) == 0) {
        if (std::chrono::high_resolution_clock::now() - start_done > timeout) {
            std::cerr << "\n========== FPGA HARDWARE HANG DETECTED ==========" << std::endl;
            print_fpga_status(coyote_thread, "TIMEOUT_CRASH");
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

        double total_ops = 2.0 * M * N * K; 
        double duration_sec = duration_us / 1000000.0; 
        double gops = (total_ops / duration_sec) / 1e9;
        
        std::cout << "-----------------------------------------" << std::endl;
        std::cout << " Performance: " << gops << " GOPS" << std::endl;
        std::cout << "-----------------------------------------" << std::endl;

        std::cout << "Syncing results back to CPU..." << std::endl;
        coyote_thread->invoke(CoyoteOper::LOCAL_SYNC, sgY);
        sleep(1); 

        std::vector<Y_TYPE> Y_rm(M * N);
        untile_matrix(Y, Y_rm.data(), M, N, M_TILE, N_TILE);

        std::cout << "Calculating CPU reference (Naive GEMM)..." << std::endl;
        Y_TYPE *Y_Naive = naiveGEMM(M, N, K, X_rm.data(), (const int8_t*)W_rm_compare.data());
        
        std::cout << "Verifying against CPU calculation..." << std::endl;
        if(assertOutput(Y_Naive, Y_rm.data(), M * N)) {
            std::cout << "Verification Passed! Hardware and CPU matrices match perfectly." << std::endl;
        } else {
            std::cout << "Verification Failed! Mismatch detected." << std::endl;
            test_success = false;
        }
        free(Y_Naive);
    }
    
    coyote_thread->freeMem(X);
    coyote_thread->freeMem(W);
    coyote_thread->freeMem(Y);
    coyote_thread->freeMem(Inst);
    
    return test_success;
}

void run_benchmark(cThread *coyote_thread) {
    std::cout << "=========================================" << std::endl;
    std::cout << "          STARTING BENCHMARKS            " << std::endl;
    std::cout << "=========================================" << std::endl;

    std::cout << "\n>>> Executing Unquantized (8-Bit) Workload <<<" << std::endl;
    run_test(coyote_thread, 128, 8192, 2048, 8);
    
    //std::cout << "\n>>> Executing Quantized (2-Bit) Workload <<<" << std::endl;
    //run_test(coyote_thread, 128, 8192, 2048, 2);

    std::cout << "\n=========================================" << std::endl;
    std::cout << "          BENCHMARKS COMPLETE            " << std::endl;
    std::cout << "=========================================" << std::endl;
}

int main(int argc, char *argv[]) {
    std::unique_ptr<cThread> coyote_thread(new cThread(DEFAULT_VFPGA_ID, getpid(), 0));

    // Support for 5th param for manual quantization testing via CLI
    if (argc >= 5) {
        int M = std::atoi(argv[1]);
        int N = std::atoi(argv[2]);
        int K = std::atoi(argv[3]);
        uint quant = std::atoi(argv[4]);
        run_test(coyote_thread.get(), M, N, K, quant);
    } else if (argc >= 4) {
        int M = std::atoi(argv[1]);
        int N = std::atoi(argv[2]);
        int K = std::atoi(argv[3]);
        // Default to Unquantized 8-bit if only M N K are provided
        run_test(coyote_thread.get(), M, N, K, 8);
    } else {
        run_benchmark(coyote_thread.get());
    }

    return EXIT_SUCCESS;
}