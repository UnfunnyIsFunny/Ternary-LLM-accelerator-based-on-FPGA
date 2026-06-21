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

// Output data type
typedef int16_t Y_TYPE; 

// Generates 8-bit Input Matrix X
void generateX(int8_t *X, int M, int K) {
    for (size_t i = 0; i < M * K; ++i) {
        X[i] = rand() % 5; 
    }
}

// Generates 8-bit Weight Matrix W
void generateW(int8_t *W, int K, int N) {
    for (size_t i = 0; i < K * N; ++i) {
        W[i] = rand() % 5; 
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

    size_t size_X = (size_t)(M * K) * sizeof(int8_t);
    size_t size_W = (size_t)(K * N) * sizeof(int8_t);
    size_t size_Y = (size_t)(M * N) * sizeof(Y_TYPE);


    // Allocate Memory 
    int8_t *X = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)size_X});
    int8_t *W = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)size_W});
    Y_TYPE *Y = (Y_TYPE *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)size_Y});

    if (!X || !Y || !W) throw std::runtime_error("Failed to allocate Coyote matrix memory");

    // 0 out everything
    //memset(X, 0, alloc_X);
    //memset(W, 0, alloc_W);
    //memset(Y, 0, alloc_Y);

    generateX(X, M, K);
    generateW(W, K, N);

    // Read generated instructions into Memory 
    std::ifstream inst_file("output.bin", std::ios::binary | std::ios::ate);
    if (!inst_file) throw std::runtime_error("Cannot open output.bin");
    std::streamsize size_INST = inst_file.tellg();
    inst_file.seekg(0, std::ios::beg);
    
    
    uint8_t *Inst = (uint8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)size_INST});
    if (!Inst) throw std::runtime_error("Failed to allocate Coyote instruction memory");
    //memset(Inst, 0, alloc_Inst);

    inst_file.read((char*)Inst, size_INST);
    inst_file.close();

    // Check data before offload to make sure its not 0
    //checkNonZero(X, alloc_X, "X Matrix");
    //checkNonZero(W, alloc_W, "W Matrix");
    //checkNonZero(Inst, actual_inst_size, "Instructions");

    // Setup syncsg structs for Offloading. 
    syncSg sgX;    sgX.addr = X;       sgX.len = (uint)size_X;
    syncSg sgW;    sgW.addr = W;       sgW.len = (uint)size_W;
    syncSg sgInst; sgInst.addr = Inst; sgInst.len = (uint)size_INST; 
    syncSg sgY;    sgY.addr = Y;       sgY.len = (uint)size_Y;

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

    // Write W N K
    coyote_thread->setCSR((uint64_t)M, CSR_M);
    coyote_thread->setCSR((uint64_t)N, CSR_N);
    coyote_thread->setCSR((uint64_t)K, CSR_K);

    print_fpga_status(coyote_thread, "BEFORE_START");

    // Start measuring
    auto t_start = std::chrono::high_resolution_clock::now();
    
    // Pulse START signal
    coyote_thread->setCSR(1, CSR_CONTROL); 
    coyote_thread->setCSR(0, CSR_CONTROL);

    // Wait until Done
    auto start_done = std::chrono::high_resolution_clock::now();
    auto last_poll  = start_done;
    const auto timeout = std::chrono::seconds(20);
    bool test_success = true;
    
    while ((coyote_thread->getCSR(CSR_CONTROL) & 0x4) == 0) {
        auto now = std::chrono::high_resolution_clock::now();
        
        // Periodically poll the FPGA during execution (every 1s)
        if (std::chrono::duration_cast<std::chrono::seconds>(now - last_poll).count() >= 1) {
            print_fpga_status(coyote_thread, "DURING_EXEC");
            last_poll = now;
        }

        if (now - start_done > timeout) {
            //stuck = true;
            std::cerr << "\nFPGA STUCK" << std::endl;
            print_fpga_status(coyote_thread, "TIMEOUT_CRASH");
            
            test_success = false;
            break;
        }
    }

    auto t_end = std::chrono::high_resolution_clock::now();
    int64_t duration_us = std::chrono::duration_cast<std::chrono::microseconds>(t_end - t_start).count();
    
    if (test_success) {
        std::cout << "Hardware execution finished in " << duration_us << " us" << std::endl;
        print_fpga_status(coyote_thread, "AFTER_EXEC");

        // SYNC data back from FPGA Memory to CPU RAM
        std::cout << "Syncing results back to CPU..." << std::endl;
        coyote_thread->invoke(CoyoteOper::LOCAL_SYNC, sgY);
        sleep(1);

        //checkNonZero(Y, size_Y, "Y Output (Post-Sync)");

        // Verification
        std::cout << "Verifying against CPU calculation..." << std::endl;
        Y_TYPE *Y_Naive = naiveGEMM(M, N, K, X, W);
        if(assertOutput(Y_Naive, Y, M * N)) {
            std::cout << "Verification Passed!" << std::endl;
        } else {
            std::cout << "Verification Failed!" << std::endl;
            test_success = false;
        }
        free(Y_Naive);
    } 

    coyote_thread->setCSR(0, CSR_CONTROL); 
    
    std::cout << "Reset Hardware" << std::endl;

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

    run_test(coyote_thread, 128, 128, 128);

    std::cout << "\n=========================================" << std::endl;
    std::cout << "          BENCHMARK COMPLETE             " << std::endl;
    std::cout << "=========================================" << std::endl;
}

int main(int argc, char *argv[]) {
    std::unique_ptr<cThread> coyote_thread(new cThread(DEFAULT_VFPGA_ID, getpid(), 0));
    std::cout << "Coyote Thread created successfully." << std::endl;
    run_benchmark(coyote_thread.get());
    return EXIT_SUCCESS;
}