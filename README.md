# PBRTQC Pipeline (R)

A fully automated R-based pipeline for patient-based real-time quality control (PBRTQC) parameter optimization using MA, MQ, and EWMA algorithms.

## Quick Start
```r
setwd("path/to/PBRTQC_pipeline/code")
source("User.R")
run_algorithm("../data/example_NSE.xls", "MA")  # or "MQ", "EWMA"
```

## Directory Structure
```
PBRTQC_pipeline/
├── code/        # algorithm scripts
├── data/        # example data
├── output/      # exported results
└── README.md
```

## License
See LICENSE.
