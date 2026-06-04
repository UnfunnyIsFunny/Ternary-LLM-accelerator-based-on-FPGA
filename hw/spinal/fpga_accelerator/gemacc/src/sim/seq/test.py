import time

N = M = K = 128

X = [1 if i == j else 0 for i in range(M) for j in range(K)]

W = [j for i in range(K) for j in range(N)]

Y = [j for i in range(M) for j in range(N)]


#print(X, W)
start = time.time()

for i in range(M):
    for j in range(N):
        for k in range(K):
            Y[i*N + j] += X[i*K + k] * W[k*K+j]

end = time.time()

print(end-start)

            


