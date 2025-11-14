# ===========================
# Algorithm Dispatcher Script
# ===========================
# Usage: run_algorithm(data_path, algorithm)
# Supported algorithms: "EWMA", "MA", "MQ"
# ===========================

run_algorithm <- function(data_path, algorithm) {
  
  # Algorithm script mapping
  scripts <- list(
    "EWMA" = "EWMA.R",
    "MA" = "MA.R", 
    "MQ" = "MQ.R"
  )
  
  # Validate algorithm name
  algorithm <- toupper(algorithm)
  if (!algorithm %in% names(scripts)) {
    stop("Invalid algorithm name! Supported: EWMA, MA, MQ")
  }
  
  # Validate data file
  if (!file.exists(data_path)) {
    stop("Data file does not exist: ", data_path)
  }
  
  # Validate script file
  script_file <- scripts[[algorithm]]
  if (!file.exists(script_file)) {
    stop("Script file does not exist: ", script_file)
  }
  
  cat("Starting", algorithm, "algorithm...\n")
  
  # Read and modify script
  script_content <- readLines(script_file, warn = FALSE)
  
  # Replace data path
  script_content <- gsub(
    'file_path\\s*<-\\s*"[^"]*"',
    paste0('file_path <- "', data_path, '"'),
    script_content
  )
  
  # Create temporary script
  temp_script <- tempfile(fileext = ".R")
  writeLines(script_content, temp_script)
  
  # Execute script
  tryCatch({
    source(temp_script, echo = FALSE)
    cat(algorithm, "algorithm completed successfully!\n")
  }, error = function(e) {
    cat("Execution error:", e$message, "\n")
  }, finally = {
    # Clean up temporary file
    if (file.exists(temp_script)) file.remove(temp_script)
  })
}


# ===========================
# Usage examples for the PBRTQC pipeline
# ===========================

# -----------------------------------------------------------
# Step 1. Download required algorithm scripts (MA / MQ / EWMA)
# -----------------------------------------------------------
# Download the following files from the "code" directory:
#   • MA.R
#   • MQ.R
#   • EWMA.R
#   • run_algorithm.R   (dispatcher)
#
# Place all files in a folder of your choice.
#
# IMPORTANT:
#   - macOS uses "/" as the path separator (e.g., "/Users/macc/Desktop/project/")
#   - Windows uses "\\" or "/" (e.g., "C:/Users/YourName/Desktop/project/")
#
# Set your working directory to the folder containing the code files:
setwd("/Users/macc/Desktop/testing")   # <-- modify this to your own path


# -----------------------------------------------------------
# Step 2. Download the testing dataset
# -----------------------------------------------------------
# Download the provided test dataset:
#     PBRTQC_testdata_8000.xlsx
#
# Save it anywhere on your computer and update the path below.
#
# Example path (modify for macOS / Windows):
testdata_path <- "/Users/macc/Desktop/testing/testdata.xlsx"
# testdata_path <- "C:/Users/YourName/Desktop/PBRTQC_testdata_8000.xlsx"


# -----------------------------------------------------------
# Step 3. Run the PBRTQC pipeline using run_algorithm()
# -----------------------------------------------------------
# You can run any of the three supported algorithms:
#    • "MA"   — Moving Average
#    • "MQ"   — Moving Quantile
#    • "EWMA" — Exponential Weighted Moving Average

# Example (modify paths according to your environment):

# Run Moving Average (MA)
run_algorithm(testdata_path, "MA")

# Run Moving Quantile (MQ)
run_algorithm(testdata_path, "MQ")

# Run EWMA
run_algorithm(testdata_path, "EWMA")
