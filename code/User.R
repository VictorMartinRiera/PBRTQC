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
    if (file.exists(temp_script)) file.remove(t emp_script)
  })
}

# Usage examples:
setwd("/Volumes/Macc/research/PBRTQC/auto/code")

run_algorithm("/Volumes/Macc/research/PBRTQC/auto/data/SD/TP1NP.xls", "MA") 
run_algorithm("/Volumes/Macc/research/PBRTQC/auto/data/SD/TP1NP.xls", "EWMA")
run_algorithm("/Volumes/Macc/research/PBRTQC/auto/data/SD/TP1NP.xls", "MQ")