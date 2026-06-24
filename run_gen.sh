#!/bin/sh
python "/home/Chris/Documents/Bachelor Thesis/Custom_Code/tools/config_gen.py" no_sim && sbt "runMain gemmacc.GenerateAccelerator"