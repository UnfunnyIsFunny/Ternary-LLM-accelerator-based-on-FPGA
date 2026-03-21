#include <stdio.h>
#include <stdlib.h>

#define N 2
#define NUM_TESTS 100

int main() {
    FILE *file = fopen("test_vectors.txt", "w");
    if (!file) return 1;

    for (int t = 0; t < NUM_TESTS; t++) {
        int A[N][N], B[N][N], C[N][N];

        // 1. Generate random inputs for A and B (keep numbers small to avoid massive outputs)
        for (int i = 0; i < N; i++) {
            for (int j = 0; j < N; j++) {
                A[i][j] = rand() % 10; 
                B[i][j] = rand() % 10;
                C[i][j] = 0; // Initialize C
            }
        }

        // 2. Compute C = A * B
        for (int i = 0; i < N; i++) {
            for (int j = 0; j < N; j++) {
                for (int k = 0; k < N; k++) {
                    C[i][j] += A[i][k] * B[k][j];
                }
            }
        }

        // 3. Write to file format: A00 A01 A10 A11 B00 B01 B10 B11 C00 C01 C10 C11
        fprintf(file, "%d %d %d %d ", A[0][0], A[0][1], A[1][0], A[1][1]);
        fprintf(file, "%d %d %d %d ", B[0][0], B[0][1], B[1][0], B[1][1]);
        fprintf(file, "%d %d %d %d\n", C[0][0], C[0][1], C[1][0], C[1][1]);
    }

    fclose(file);
    printf("Successfully generated %d test vectors.\n", NUM_TESTS);
    return 0;
}