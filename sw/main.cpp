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
#include "coyote/cThread.hpp" //included coyote/ path to fix error
using namespace coyote;

// Default vFPGA to assign cThreads to
#define DEFAULT_VFPGA_ID 0

// ---------------------------------------------------------
// CSR Register Map (Matched to TopLevel AXI-Lite Addresses)
// Coyote setCSR(value, idx) writes to BAR0 + (idx * 8)
// ---------------------------------------------------------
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
typedef int16_t Y_TYPE; // Usually y's bitwidth is at least the sum of X and W's bitwidth

// Generates 8-bit Input Matrix X
void generateX(int8_t *X, int M, int K) {
    for (size_t i = 0; i < M; ++i) {
        for (size_t j = 0; i < K; ++i) {
            X[i][j] = (i == j) ? 1 : 0;
        } 
    }
}

// Generates 8-bit Weight Matrix W
void generateW(int8_t *W, int K, int N) {
   for (size_t i = 0; i < M; ++i) {
        for (size_t j = 0; i < K; ++i) {
            X[i][j] = j % 64; // no overflow, predictable values
        } 
    }
}

// Verify output
void assertOutput(const Y_TYPE *arr1, const Y_TYPE *arr2, size_t size) {
    int errors = 0;
    for (size_t i = 0; i < size; ++i) {
        if (arr1[i] != arr2[i]) {
            std::cerr << "Mismatch at index " << i << ": Expected "
                      << arr1[i] << " != FPGA " << arr2[i] << std::endl;
            errors++;
            if(errors > 10) {
                std::cerr << "Too many errors, aborting verification." << std::endl;
                assert(false && "Arrays differ!");
            }
        }
    }
    if (errors > 0) assert(false && "Arrays differ!");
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

// Run individual GEMM test
void run_test(cThread *coyote_thread, int M, int N, int K) {
    std::cout << "\n=== Running Testcase: M=" << M << ", N=" << N << ", K=" << K << " ===" << std::endl;

    size_t size_X = (size_t)(M * K) * sizeof(int8_t);
    size_t size_W = (size_t)(K * N) * sizeof(int8_t);
    size_t size_Y = (size_t)(M * N) * sizeof(Y_TYPE);
    size_t size_Inst = 10756112; // instructions for 512x512

    // Add 4KB padding to prevent TLB page 
    size_t alloc_X = size_X + 4096;
    size_t alloc_W = size_W + 4096;
    size_t alloc_Y = size_Y + 4096;

    // Allocate Memory using the padded sizes
    int8_t *X = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_X});
    int8_t *W = (int8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_W});
    Y_TYPE *Y = (Y_TYPE *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)alloc_Y});
    uint8_t *Inst = (uint8_t *)coyote_thread->getMem({CoyoteAllocType::HPF, (uint)size_Inst});

    if (!X || !Y || !W || !Inst) throw std::runtime_error("Failed to allocate Coyote memory");

    // 0 out everything
    memset(X, 0, alloc_X);
    memset(W, 0, alloc_W);
    memset(Y, 0, alloc_Y);
    memset(Inst, 0, size_Inst); 

    generateX(X, M, K);
    generateW(W, K, N);

    // Compile Instructions using Python script
    // We skip this and use precompiled instruction to save us the headache of running python xD
    /* std::cout << "Compiling instructions..." << std::endl;
    std::string cmd = "python3 ../tools/compiler.py run " 
                    + std::to_string(M) + " " + std::to_string(N) + " " + std::to_string(K) + " "
                    + std::to_string((uint64_t)X) + " " + std::to_string((uint64_t)W) + " " + std::to_string((uint64_t)Y);
    
    int ret = system(cmd.c_str());
    if (ret != 0) throw std::runtime_error("Python compiler failed!"); */

    // Read generated instructions into Memory
    std::ifstream inst_file("output.bin", std::ios::binary | std::ios::ate);
    if (!inst_file) throw std::runtime_error("Cannot open output.bin");
    std::streamsize actual_inst_size = inst_file.tellg();
    inst_file.seekg(0, std::ios::beg);
    inst_file.read((char*)Inst, actual_inst_size);
    inst_file.close();

    // Setup syncsg structs for Offloading
    syncSg sgX;    sgX.addr = X;       sgX.len = (uint)alloc_X;
    syncSg sgW;    sgW.addr = W;       sgW.len = (uint)alloc_W;
    syncSg sgInst; sgInst.addr = Inst; sgInst.len = (uint)size_Inst; // Offload fully padded region
    syncSg sgY;    sgY.addr = Y;       sgY.len = (uint)alloc_Y;

    // OFFLOAD data to FPGA Memory
    std::cout << "Offloading data to FPGA..." << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgX);
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgW);
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgInst);
    coyote_thread->invoke(CoyoteOper::LOCAL_OFFLOAD, sgY); // Offload target buffer as well
    sleep(1);

    // Set Registers to point to hardware base addr
    coyote_thread->setCSR((uint64_t)X, CSR_ADDR_X);
    coyote_thread->setCSR((uint64_t)W, CSR_ADDR_W);
    coyote_thread->setCSR((uint64_t)Y, CSR_ADDR_Y);
    coyote_thread->setCSR((uint64_t)Inst, CSR_ADDR_INST);

    // Write W N K
    coyote_thread->setCSR((uint64_t)M, CSR_M);
    coyote_thread->setCSR((uint64_t)N, CSR_N);
    coyote_thread->setCSR((uint64_t)K, CSR_K);

    // Start measuring
    auto t_start = std::chrono::high_resolution_clock::now();
    
    // Pulse START signal
    coyote_thread->setCSR(1, CSR_CONTROL); 
    coyote_thread->setCSR(0, CSR_CONTROL);

    // Wait until Done
    auto start_done = std::chrono::high_resolution_clock::now();
    const auto timeout = std::chrono::seconds(20);
    
    while ((coyote_thread->getCSR(CSR_CONTROL) & 0x4) == 0) {
        if (std::chrono::high_resolution_clock::now() - start_done > timeout) {
            std::cerr << "\n========== FPGA HARDWARE HANG DETECTED ==========" << std::endl;
            
            // Query DEBUG registers
            uint32_t pc        = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_PC);
            uint32_t beats     = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_INSTR_BEATS);
            uint32_t load_cmds = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_LOAD_CMDS);
            uint32_t load_rsps = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_LOAD_RSPS);
            uint32_t fsm_state = (uint32_t)coyote_thread->getCSR(CSR_DEBUG_FSM);

            std::cerr << "Program Counter (PC): " << pc << std::endl;
            std::cerr << "Instruction Beats Fetched: " << beats << std::endl;
            std::cerr << "Matrix Load AXI Cmds Sent: " << load_cmds << std::endl;
            std::cerr << "Matrix Load AXI Rsps Recv: " << load_rsps << std::endl;
            std::cerr << "FSM State (Raw Hex):  0x" << std::hex << fsm_state << std::dec << std::endl;
            std::cerr << "=================================================\n" << std::endl;
            
            // Abort immediately to prevent hangup
            throw std::runtime_error("FPGA Hardware Timeout: Aborting test to prevent driver hang.");
        }
    }

    auto t_end = std::chrono::high_resolution_clock::now();
    int64_t duration_us = std::chrono::duration_cast<std::chrono::microseconds>(t_end - t_start).count();
    std::cout << "Hardware execution finished in " << duration_us << " us" << std::endl;

    // SYNC data back from FPGA Memory to CPU RAM
    std::cout << "Syncing results back to CPU..." << std::endl;
    coyote_thread->invoke(CoyoteOper::LOCAL_SYNC, sgY);
    sleep(1);

    // Verification
    std::cout << "Verifying against CPU calculation..." << std::endl;
    Y_TYPE *Y_Naive = naiveGEMM(M, N, K, X, W);
    assertOutput(Y_Naive, Y, M * N);
    std::cout << "Verification Passed!" << std::endl;

    // Free Memory
    free(Y_Naive);
    coyote_thread->freeMem(X);
    coyote_thread->freeMem(W);
    coyote_thread->freeMem(Y);
    coyote_thread->freeMem(Inst);
}

// Evaluation benchmark
void run_benchmark(cThread *coyote_thread) {
    std::cout << "=========================================" << std::endl;
    std::cout << "          STARTING BENCHMARK             " << std::endl;
    std::cout << "=========================================" << std::endl;

    // Reduced to single 512x512 matrix multiplication test
    run_test(coyote_thread, 512, 512, 512);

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