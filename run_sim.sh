#!/bin/bash

# 1. Run config_gen once to generate the base environment (tiles, opcodes, etc.)
python "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/config_gen.py" sim

# 2. Check arguments
if [ "$#" -eq 0 ]; then
    echo "Usage: ./run_sim.sh M1 N1 K1 [M2 N2 K2 ...]"
    echo "Example: ./run_sim.sh 32 32 32 64 64 64 128 128 128"
    exit 1
fi

if [ $(($# % 3)) -ne 0 ]; then
    echo "Error: Arguments must be in triplets of (M N K)"
    exit 1
fi

echo "========================================="
echo " Starting Batch Simulation"
echo "========================================="

declare -a results

# Loop through all M, N, K triplets
while [ "$#" -gt 0 ]; do
    M=$1
    N=$2
    K=$3
    shift 3
    
    echo "-----------------------------------------"
    echo " Running Simulation: M=$M, N=$N, K=$K"
    echo "-----------------------------------------"
    
    # Run SBT with arguments passed directly to the Scala App
    OUTPUT=$(sbt "runMain gemmacc.sim.TopLevelTestbench $M $N $K")
    
    # Print the live SBT output to the terminal so you can monitor progress
    echo "$OUTPUT"
    
    # Extract the hardware execution time using grep and awk
    TIME_NS=$(echo "$OUTPUT" | grep "FPGA Hardware Time:" | grep -o "[0-9]* ns" | awk '{print $1}')
    
    if [ -n "$TIME_NS" ]; then
        results+=("M=$M, N=$N, K=$K | Execution Time: ${TIME_NS} ns")
    else
        results+=("M=$M, N=$N, K=$K | FAILED (Time not found)")
    fi
done

# Print Summary Report
echo ""
echo "========================================="
echo " Simulation Report (Hardware Execution)"
echo "========================================="
for res in "${results[@]}"; do
    echo " $res"
done
echo "========================================="
curl -d "Simulation $M, $N, $K complete" https://ntfy.sh/cdociu_fpga_alerts_99