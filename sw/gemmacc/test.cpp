// creates quantized W arrays for W bitwidths smaller than 8 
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
#include <format>
#include <iomanip>
#include <cstdint>
#include <bitset>

void generateW_quantized(uint8_t*W, uint8_t*compare_W, int K, int N, uint quantization) {
    // generate quantized W as input for fpga
    if(quantization > 8){
        std::cerr << "\n Quantization should be smaller than 8 bits, otherwise use generate W function.";
    }

    uint weights_per_byte = ((uint) sizeof(int8_t))*8 / quantization;
    uint current_byte = 0;
    uint8_t quant_max_int = ((1 << quantization) -1);
    //std::cout << "\n Weights per byte:" << weights_per_byte;
    for (size_t i = 0; i < K; ++i) {
        for (size_t j = 0; j < N; j++) {
            compare_W[i*N + j] = j % quant_max_int;
            }

        }
    

    size_t rounded_total_bytes = (quantization*K*N+8-1) /8;
    std::cout << "\nrounded_total_bytes: " << rounded_total_bytes << '\n';
    size_t col_idx = 0;
    for(size_t byte = 0; byte < rounded_total_bytes; ++byte){
        uint8_t value = 0;
        for (size_t curr_weight = 0; curr_weight < weights_per_byte; ++curr_weight){
            uint8_t curr_weight_value = (col_idx) % quant_max_int;  // values should be no larger than MAX_INT for our bitwidth.
            col_idx = (col_idx + 1) % N;

            value |= (curr_weight_value << (curr_weight*quantization));
        }
        W[byte] = value;

    }

} 

int main(int argc, char *argv[]) {

    size_t N = 16;
    size_t K = 16;
    uint quantization = 2;

    uint weights_per_byte = ((uint) sizeof(int8_t))*8 / quantization;


    size_t rounded_total_bytes = (quantization*K*N+8-1) /8;
    uint8_t*W = (uint8_t*) malloc(rounded_total_bytes);
    std::cout<<'\n' << "Size of reference matrix: " << (K*N*sizeof(int8_t)) << ""<<'\n';
    std::cout<<"Size of quantized matrix: " << rounded_total_bytes << '\n';

    uint8_t*compare_W = (uint8_t*) malloc((K*N*sizeof(int8_t)));
    
    generateW_quantized(W, compare_W, K, N, quantization);
    
    for(size_t k=0; k<K; ++k){
        for(size_t n=0; n<N; ++n){
            std::cout << "0x" 
              << std::hex << std::setw(2) << std::setfill('0') 
              << static_cast<int>(static_cast<uint8_t>(compare_W[k*N + n])) 
              << ' ';
            if(!((n+1) % weights_per_byte) && n>0) std::cout<<"  ";
        }
        std::cout << '\n';
    }

    std::cout << '\n';
    for(size_t i = 0; i<(N*(4) + (N-1) + (2*(N/weights_per_byte-1))); i++) std::cout << "=";
    std::cout << '\n';


    for(size_t byte = 0; byte < rounded_total_bytes; ++byte){
        if(weights_per_byte <= 2){
            std::cout << "0x" 
                << std::hex << std::setw(2) << std::setfill('0') 
                << static_cast<int>(static_cast<uint8_t>(W[byte])) 
                << ' ';
        
        } else std::cout << "0b" << std::bitset<8>(W[byte]) << " ";

        if(!((byte+1) % (N/weights_per_byte))) std::cout << "\n";
    }


    return EXIT_SUCCESS;
}