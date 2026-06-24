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
#define N_TILE 8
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
#define CSR_INSTR_COUNT        14 // 0x70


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

// Generates 8-bit Weight Matrix W
void generateW(int8_t *W, int K, int N) {
    for (size_t i = 0; i < K; ++i) {
        for (size_t j = 0; j < N; ++j) { // Fixed NK to N
            W[i*N + j] = j % 64;         // Fixed X to W
        }
    }
}



// --- NEW HELPER FUNCTIONS FOR BLOCK-LINEAR TILING ---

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
// ----------------------------------------------------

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

    std::cout << "[" << label << "] "
              << "PC: " << pc
              << " | Beats: " << beats
              << " | LdCmds: " << load_cmds
              << " | LdRsps: " << load_rsps
              << " | FSM State: 0x" << std::hex << fsm_state << std::dec << std::endl;
}

// Run individual GEMM test
bool run_test(cThread *coyote_thread, int M, int N, int K) {
    std::cout << "\n=== Running Testcase: M=" << M << ", N=" << N << ", K=" << K << " ===" << std::endl;

    // 1. Determine Tile Grid Dimensions
    int M_TILES = (M + M_TILE - 1) / M_TILE;
    int N_TILES = (N + N_TILE - 1) / N_TILE;
    int K_TILES = (K + K_TILE - 1) / K_TILE;

    // 2. Calculate Tiled Matrix Footprints
    size_t size_X_tiled = M_TILES * K_TILES * M_TILE * K_TILE * sizeof(int8_t);
    size_t size_W_tiled = K_TILES * N_TILES * K_TILE * N_TILE * sizeof(int8_t);
    size_t size_Y_tiled = M_TILES * N_TILES * M_TILE * N_TILE * sizeof(Y_TYPE);

    // Force 4KB alignment on allocations to prevent TLB page faults from FPGA over-fetching 
    size_t alloc_X = ((size_X_tiled + 4095) / 4096) * 4096 + 4096;
    size_t alloc_W = ((size_W_tiled + 4095) / 4096) * 4096 + 4096;
    size_t alloc_Y = ((size_Y_tiled + 4095) / 4096) * 4096 + 4096;

    // Allocate FPGA Memory using the padded sizes
    int8_t *X = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_X});
    int8_t *W = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_W});
    Y_TYPE *Y = (Y_TYPE *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_Y});

    if (!X || !Y || !W) throw std::runtime_error("Failed to allocate Coyote matrix memory");

    // 0 out everything
    memset(X, 0, alloc_X);
    memset(W, 0, alloc_W);
    memset(Y, 0, alloc_Y);

    // 3. Generate CPU Row-Major Source Data
    std::vector<int8_t> X_rm(M * K);
    std::vector<int8_t> W_rm(K * N);
    generateX(X_rm.data(), M, K);
    generateW(W_rm.data(), K, N);

    // 4. Repack Row-Major Data into Block-Linear (Tiled) layout directly into FPGA buffers
    tile_matrix(X_rm.data(), X, M, K, M_TILE, K_TILE);
    tile_matrix(W_rm.data(), W, K, N, K_TILE, N_TILE);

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

    // Check data before offload to ensure buffers are properly populated
    checkNonZero(X, size_X_tiled, "X Matrix (Tiled)");
    checkNonZero(W, size_W_tiled, "W Matrix (Tiled)");
    checkNonZero(Inst, actual_inst_size, "Instructions");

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

    sleep(1);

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


    // Print status BEFORE starting
    //print_fpga_status(coyote_thread, "BEFORE_START");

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
            //print_fpga_status(coyote_thread, "DURING_EXEC");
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
    
    if (test_success) {
        std::cout << "Hardware execution finished in " << duration_us << " us" << std::endl;

        // --- NEW: Calculate and Print GOPS ---
        // 1. Cast dimensions to double to prevent integer overflow on massive matrices
        double total_ops = 2.0 * M * N * K; 
        
        // 2. Convert microseconds to seconds
        double duration_sec = duration_us / 1000000.0; 
        
        // 3. Calculate GOPS (divide by 1 billion)
        double gops = (total_ops / duration_sec) / 1e9;
        
        std::cout << "-----------------------------------------" << std::endl;
        std::cout << " Performance: " << gops << " GOPS" << std::endl;
        std::cout << "-----------------------------------------" << std::endl;

        // SYNC data back from FPGA Memory to CPU RAM
        std::cout << "Syncing results back to CPU..." << std::endl;
        print_fpga_status(coyote_thread, "AFTER_EXEC");

        // SYNC data back from FPGA Memory to CPU RAM
        std::cout << "Syncing results back to CPU..." << std::endl;
        coyote_thread->invoke(CoyoteOper::LOCAL_SYNC, sgY);
        sleep(1);

        // Check if FPGA actually wrote non-zero data back to Y
        checkNonZero(Y, size_Y_tiled, "Y Output (Post-Sync)");

        // 5. Reconstruct Tiled Y data back into standard CPU Row-Major layout
        std::vector<Y_TYPE> Y_rm(M * N);
        untile_matrix(Y, Y_rm.data(), M, N, M_TILE, N_TILE);

        // Verification against the Row-Major CPU inputs
        std::cout << "Verifying against CPU calculation..." << std::endl;
        Y_TYPE *Y_Naive = naiveGEMM(M, N, K, X_rm.data(), W_rm.data());
        
        if(assertOutput(Y_Naive, Y_rm.data(), M * N)) {
            std::cout << "Verification Passed! Matrices match perfectly." << std::endl;
        } else {
            std::cout << "Verification Failed!" << std::endl;
            test_success = false;
        }
        free(Y_Naive);
    } else {
        std::cout << "Skipping LOCAL_SYNC and verification due to hardware timeout to prevent PCIe driver deadlock!" << std::endl;
    }

    coyote_thread->setCSR(0, CSR_CONTROL); 
    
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

    run_test(coyote_thread, 256, 14336, 4096);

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