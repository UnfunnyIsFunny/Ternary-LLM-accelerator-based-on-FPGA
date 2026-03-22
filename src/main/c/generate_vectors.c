#include <stdio.h>
#include <stdlib.h>
#include <math.h>

#define N 4
#define M 4
#define K 4
#define N_SLICE 2
#define K_SLICE 4
#define NUM_TESTS 100
#define SPARSITY 0.5

int main() {
    // this will be for testing sparse formats
    unsigned int nz_entries = N*K; //calculate number of nonzero entries in weight matrix

    FILE *file = fopen("test_vectors.txt", "w");
    if (!file) return 1;

    for (int t = 0; t < NUM_TESTS; t++) {
        int X[M][K], W[K][M], Y[M][N]; // W will be in the Custom Uniformly Grouped Merged Ternary Compressed Sparse Column format 

        // 1. Generate random inputs for W and X, W will be ternary and X random integers
        for (int i = 0; i < N; i++) {
            for (int j = 0; j < N; j++) {
                X[i][j] = rand() % 100; 
                W[i][j] = (rand() % 2) * (-1 * (rand() % 2)); // first we generate either 1 or 0 then determine the sign!
                Y[i][j] = 0; // Initialize C
            }
        }
        
        // =====The Code commented below is for testing sparse format==============

        // int entries = (int) ceil((1-SPARSITY)* K) / 2;

        // int T = ((N*entries) + N_SLICE-1) / N_SLICE; // make ssure T is always rounded up
        // int S = 2*N_SLICE;

        // int w_compressed[T][S];

        // 2. Compute Y = X * W
        for (int i = 0; i < N; i++) {
            for (int j = 0; j < N; j++) {
                for (int k = 0; k < N; k++) {
                    Y[i][j] += X[i][k] * W[k][j];
                }
            }
        }

        // 3. Write to file format: X00, X01....W00, W01 etc.
        for (int i = 0; i < M; i++) {
            for (int j = 0; j < K; j++) {
                fprintf(file, "%d ", X[i][j]);
            }
        }
        for (int i = 0; i < K; i++) {
            for (int j = 0; j < N; j++) {
                fprintf(file, "%d ", W[i][j]);
            }
        }
        for (int i = 0; i < M; i++) {
            for (int j = 0; j < N; j++) {
                if(i==M-1 && j==N-1) fprintf(file, "%d\n", Y[i][j]);
                else fprintf(file, "%d ", Y[i][j]);
            }
        }

    }

    fclose(file);
    printf("Successfully generated %d test vectors.\n", NUM_TESTS);
    return 0;
}