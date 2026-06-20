# CMake configuration
# Coyote has its own internal build system, which must be sourced when synthesizing bitstreams
# This can be done using find_package(CoyoteHW REQUIRED)
cmake_minimum_required(VERSION 3.5)
set(CYT_DIR ${CMAKE_SOURCE_DIR}/../../../)
set(CMAKE_MODULE_PATH ${CMAKE_MODULE_PATH} ${CYT_DIR}/cmake)
find_package(CoyoteHW REQUIRED)

project(perf_GEMM)
message("*** GEMMM [Hardware Build] and 4 AXI Cards ***")

# set FPGA - Shien
set(FDEV_NAME "u55c")
set(EN_STRM 0) # No Host CPU to FPGA stream: Use Data Offload instead.
set(N_REGIONS 1) # One vFPGA

set(EN_MEM 1)  # Enable FPGA HBM
set(N_CARD_AXI 1) # 8 HBM channels


set(BUILD_OPT 1) # Enable build optimization to meet RDMA timming
set(EN_ACLK 1)


# Default system clock
set(ACLK_F 200 CACHE STRING "System clock frequency")

# Enable clock domain crossing for the network stack

# Target network clock crossing, if EN_NCLK=1

# Enable clock domain crossing for the user logic  CACHE STRING "User clock crossing (300 MHz by default)"
set(EN_UCLK 0)

# Target user logic clock crossing, if EN_UCLK=1
set(UCLK_F 200)

# Static layer clock frequency; only applicable to Versal devices,
# since it can be dynamically generated from the CIPS
# On UltraScale+ devices, it is always 250 MHz
# For PCIe Gen4x16 or Gen5x8, it's recommended to set it and ACLK_F to 400 MHz
set(SCLK_F 200 CACHE STRING "Static layer clock frequency")


validation_checks_hw()

load_apps (
       VFPGA_C0_0 "src"
    )

 create_hw()
