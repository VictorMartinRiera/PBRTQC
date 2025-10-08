# ===========================
# Step 1 Load Required Libraries
# ===========================
library(readxl)    # For reading Excel files
library(dplyr)     # For data manipulation
library(openxlsx)  # For writing Excel files
library(ggplot2)   # For visualization
library(zoo)       # For moving average calculations
library(parallel)  # For parallel computing
library(forecast)  # For Box-Cox transformation

# ===========================
# Step 2: Load, clean, and visualize data
# ===========================

# ---- Set data source ----
file_path <- "/Users/macc/Desktop/df.xlsx"       # ⚠️ Replace with your own Excel file path

# ---- Load Excel data ----
data_raw <- read_excel(file_path)

# ---- Filter instrument and clean numeric values ----
data <- data_raw %>%
  mutate(result = as.numeric(gsub("[<>]", "", result))) %>%
  filter(!is.na(result))  # Remove rows with NA in result

data <- data_raw %>%
  mutate(
    result = gsub("[^0-9\\.]", "", result),               
    result = as.numeric(result)                       
  ) %>%
  filter(!is.na(result))  

# ---- Apply Box-Cox transformation before outlier removal ----
apply_boxcox_transformation <- function(data_vector) {
  # Ensure all values are positive for Box-Cox transformation
  if (any(data_vector <= 0, na.rm = TRUE)) {
    # Add a small constant to make all values positive
    min_val <- min(data_vector, na.rm = TRUE)
    if (min_val <= 0) {
      data_vector <- data_vector - min_val + 1
      cat("Added constant", -(min_val - 1), "to make all values positive for Box-Cox transformation\n")
    }
  }
  
  # Find optimal lambda for Box-Cox transformation
  tryCatch({
    lambda_optimal <- BoxCox.lambda(data_vector, method = "loglik")
    cat("Optimal Box-Cox lambda:", lambda_optimal, "\n")
    
    # Apply Box-Cox transformation
    if (abs(lambda_optimal) < 1e-6) {
      # When lambda is close to 0, use log transformation
      transformed_data <- log(data_vector)
      cat("Applied log transformation (lambda ≈ 0)\n")
    } else {
      # Apply Box-Cox transformation
      transformed_data <- (data_vector^lambda_optimal - 1) / lambda_optimal
      cat("Applied Box-Cox transformation with lambda =", lambda_optimal, "\n")
    }
    
    return(list(
      transformed_data = transformed_data,
      lambda = lambda_optimal,
      original_data = data_vector
    ))
  }, error = function(e) {
    cat("Box-Cox transformation failed:", e$message, "\n")
    cat("Using original data without transformation\n")
    return(list(
      transformed_data = data_vector,
      lambda = 1,
      original_data = data_vector
    ))
  })
}

# Apply Box-Cox transformation
boxcox_result <- apply_boxcox_transformation(data$result)
data$result_transformed <- boxcox_result$transformed_data

# ---- Check for negative values after transformation and apply offset if needed ----
if (any(data$result_transformed < 0, na.rm = TRUE)) {
  min_transformed <- min(data$result_transformed, na.rm = TRUE)
  offset <- abs(min_transformed) + 0.001  # Small positive offset
  data$result_transformed <- data$result_transformed + offset
  cat("Found negative values after transformation. Applied offset of", offset, "\n")
  cat("New range after offset: [", min(data$result_transformed, na.rm = TRUE), ",", 
      max(data$result_transformed, na.rm = TRUE), "]\n")
} else {
  cat("No negative values found after transformation\n")
}

lambda_boxcox <- boxcox_result$lambda

# ---- Visualize result distribution (after Box-Cox transformation) ----
Q1 <- quantile(data$result_transformed, 0.25, na.rm = TRUE)
Q3 <- quantile(data$result_transformed, 0.75, na.rm = TRUE)
IQR_value <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value
data_clean <- data %>%
  filter(result_transformed >= lower_bound, result_transformed <= upper_bound)

# Create comparison plots
pp_original <- ggplot(data, aes(x = result)) +
  geom_histogram(fill = "lightblue", alpha = 0.7, bins = 50) +
  labs(
    title = "Histogram of Original Result Values",
    x = "Original Result",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 14)

pp_transformed <- ggplot(data, aes(x = result_transformed)) +
  geom_histogram(fill = "lightgreen", alpha = 0.7, bins = 50) +
  labs(
    title = paste("Histogram of Box-Cox Transformed Result Values (λ =", round(lambda_boxcox, 3), ")"),
    x = "Transformed Result",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 14)

pp_clean <- ggplot(data_clean, aes(x = result_transformed)) +
  geom_histogram(fill = "skyblue", alpha = 0.7, bins = 50) +
  labs(
    title = "Histogram of Cleaned Transformed Result Values",
    x = "Cleaned Transformed Result",
    y = "Frequency"
  ) +
  theme_minimal(base_size = 14)

# Print plots
print(pp_original)
print(pp_transformed)
print(pp_clean)

# Use cleaned data for further analysis, and use transformed values for analysis
data <- data_clean


# ---- Check data size and perform upsampling ----
if (nrow(data) < 8000) {
  # Set parameters
  target_size <- 8000
  current_size <- nrow(data)
  samples_needed <- target_size - current_size
  
  # Set random seed
  set.seed(123)
  
  # Save column names to ensure consistency
  original_columns <- names(data)
  
  # Get the latest time
  test_time_dt <- as.POSIXct(data$test_time)
  latest_time <- max(test_time_dt, na.rm = TRUE)
  
  # Start from the next day at 8:00
  next_day_start <- as.POSIXct(as.Date(latest_time) + 1) + 8 * 3600
  
  # Parameters for daily sampling
  samples_per_day <- 400
  hours_per_day <- 10  # 8:00-18:00
  
  # Generate synthetic data
  synthetic_data_list <- list()
  generated_samples <- 0
  day_offset <- 0
  
  while (generated_samples < samples_needed) {
    # Calculate samples for this day
    samples_this_day <- min(samples_per_day, samples_needed - generated_samples)
    
    # Generate times for this day (8:00-18:00)
    day_start <- next_day_start + day_offset * 86400  # 86400 seconds per day
    random_seconds <- sort(runif(samples_this_day, 0, hours_per_day * 3600))
    synthetic_times <- day_start + random_seconds
    
    # Randomly sample indices from original data
    indices <- sample(1:current_size, samples_this_day, replace = TRUE)
    
    # Sample from original data (random sampling with replacement)
    day_data <- data[indices, , drop = FALSE]
    
    # Update test_time
    day_data$test_time <- synthetic_times
    
    # Add perturbation to result (±0.1%)
    perturbation_factors <- runif(samples_this_day, 0.999, 1.001)
    day_data$result <- day_data$result * perturbation_factors
    
    # Ensure columns match exactly
    day_data <- day_data[, original_columns, drop = FALSE]
    
    # Store in list
    synthetic_data_list[[day_offset + 1]] <- day_data
    
    # Update counters
    generated_samples <- generated_samples + samples_this_day
    day_offset <- day_offset + 1
  }
  
  # Combine all synthetic data
  synthetic_data <- do.call(rbind, synthetic_data_list)
  
  # Ensure both datasets have exact same columns in same order
  data <- data[, original_columns, drop = FALSE]
  synthetic_data <- synthetic_data[, original_columns, drop = FALSE]
  
  # Combine original and synthetic data
  data <- rbind(data, synthetic_data)
  
  # Recalculate lambda_boxcox using the combined data
  cat("\n--- Recalculating Box-Cox lambda with combined data ---\n")
  
  # Check if result has any non-positive values
  if (any(data$result <= 0, na.rm = TRUE)) {
    offset <- abs(min(data$result, na.rm = TRUE)) + 1
    data_for_boxcox <- data$result + offset
    cat("Added offset:", offset, "to handle non-positive values\n")
  } else {
    offset <- 0
    data_for_boxcox <- data$result
  }
  
  # Perform Box-Cox transformation to find optimal lambda
  bc_result <- MASS::boxcox(lm(data_for_boxcox ~ 1), plotit = FALSE)
  lambda_boxcox <- bc_result$x[which.max(bc_result$y)]
  
  cat("New optimal lambda:", lambda_boxcox, "\n")
  
  # Apply Box-Cox transformation with new lambda
  if (abs(lambda_boxcox) < 1e-6) {
    data$result_transformed <- log(data_for_boxcox)
    cat("Applied log transformation (lambda ≈ 0)\n")
  } else {
    data$result_transformed <- (data_for_boxcox^lambda_boxcox - 1) / lambda_boxcox
    cat("Applied Box-Cox transformation with lambda =", lambda_boxcox, "\n")
  }
  
  # Check and shift if there are negative values after transformation
  min_transformed <- min(data$result_transformed, na.rm = TRUE)
  if (min_transformed < 0) {
    shift_amount <- abs(min_transformed) + 1
    data$result_transformed <- data$result_transformed + shift_amount
    cat("Shifted transformed data by", shift_amount, "to ensure all positive values\n")
    cat("New range: [", min(data$result_transformed, na.rm = TRUE), ",", 
        max(data$result_transformed, na.rm = TRUE), "]\n")
  } else {
    cat("No shift needed - all transformed values are positive\n")
  }
  
  # Final notification
  cat("\n=== Upsampling Notification ===\n")
  cat("Data size was insufficient (<8000 samples).\n")
  cat("Original samples:", current_size, "(rows 1-", current_size, ")\n")
  cat("Synthetic samples added:", samples_needed, "(rows", current_size + 1, "-", target_size, ")\n")
  cat("Total samples after upsampling:", nrow(data), "\n")
  cat("Days of synthetic data generated:", day_offset, "\n")
  cat("Average samples per synthetic day:", round(samples_needed / day_offset, 1), "\n")
  cat("===============================\n")
}






# ===========================
# Step 3: Split training/testing sets and create error data
# ===========================

# ---- Automatic data selection and splitting ----
# Check total data availability
total_records <- nrow(data)
target_records <- 7000

cat("Total available records:", total_records, "\n")

if (total_records < target_records) {
  cat("❌ Error: Data quantity insufficient!\n")
  cat("Available records:", total_records, "\n")
  cat("Required records:", target_records, "\n")
  cat("Missing records:", target_records - total_records, "\n")
  cat("\n📋 Suggestions:\n")
  cat("1. Check your data source file:", file_path, "\n")
  cat("2. Verify data filtering conditions\n")
  cat("3. Collect more data to meet the minimum requirement\n")
  cat("4. Consider adjusting target_records if appropriate\n")
  cat("\n🛑 Program terminated. Please supplement data and try again.\n")
  stop("Insufficient data: Need ", target_records, " records, but only ", total_records, " available.")
} else {
  # Select the latest 7000 records based on time order
  data_selected <- data %>%
    arrange(test_time) %>%
    tail(target_records)
  cat("✅ Selected latest", target_records, "records for analysis\n")
}

# Split into training (first half) and testing (second half) sets
split_point <- floor(nrow(data_selected) / 2)

train <- data_selected %>% 
  slice(1:split_point)

test <- data_selected %>% 
  slice((split_point + 1):nrow(data_selected))

cat("Training set size:", nrow(train), "records\n")
cat("Testing set size:", nrow(test), "records\n")
cat("Training period: from", as.character(min(train$test_time)), "to", as.character(max(train$test_time)), "\n")
cat("Testing period: from", as.character(min(test$test_time)), "to", as.character(max(test$test_time)), "\n")

# ---- Function to simulate error data ----
simulate_error_data <- function(data, error_percentages) {
  set.seed(123)  # Set seed for reproducibility
  error_data_list <- list()
  
  for (error in error_percentages) {
    # Create decreasing error data
    modified_data_decrease <- data
    modified_data_decrease$error <- 0    # Initialize error flag
    modified_data_decrease$seg <- 0      # Initialize segment ID
    
    # Create increasing error data
    modified_data_increase <- data
    modified_data_increase$error <- 0    # Initialize error flag
    modified_data_increase$seg <- 0      # Initialize segment ID
    
    # Generate 5 error segments
    segment_indices <- numeric(5)
    segment_indices[1] <- sample(10:100, 1)  # First segment starts between 10-100
    
    # Generate subsequent segment positions
    for (i in 2:5) {
      segment_indices[i] <- segment_indices[i-1] + sample(550:600, 1)  # At least 550 points apart
      if (segment_indices[i] > (nrow(data) - 200)) {
        segment_indices <- segment_indices[1:(i-1)]  # Don't exceed data range
        break
      }
    }
    
    # Apply errors to each segment - using transformed values
    for (i in seq_along(segment_indices)) {
      idx <- segment_indices[i]
      segment_length <- sample(100:300, 1)  # Random segment length
      end_idx <- min(idx + segment_length - 1, nrow(data))  # Don't exceed data range
      
      # Apply decreasing error to transformed values
      modified_data_decrease$result_transformed[idx:end_idx] <- 
        modified_data_decrease$result_transformed[idx:end_idx] * (1 - error)
      modified_data_decrease$error[idx:end_idx] <- 1  # Mark as error data
      modified_data_decrease$seg[idx:end_idx] <- i    # Mark segment ID
      
      # Apply increasing error to transformed values
      modified_data_increase$result_transformed[idx:end_idx] <- 
        modified_data_increase$result_transformed[idx:end_idx] * (1 + error)
      modified_data_increase$error[idx:end_idx] <- 1  # Mark as error data
      modified_data_increase$seg[idx:end_idx] <- i    # Mark segment ID
    }
    
    # Store results with descriptive names
    error_data_list[[paste0("error_decrease_", error * 100)]] <- modified_data_decrease
    error_data_list[[paste0("error_increase_", error * 100)]] <- modified_data_increase
  }
  
  return(error_data_list)
}

# ---- Define error percentages and create error data ----
error_percentages <- seq(0.10, 1.00, by = 0.20)

cat("Creating error data for training set...\n")
train_error_data <- simulate_error_data(train, error_percentages)

cat("Creating error data for testing set...\n") 
test_error_data <- simulate_error_data(test, error_percentages)

# ---- Display summary ----
create_error_summary_table <- function(error_data_list, dataset_name) {
  
  summary_list <- list()
  
  for (error_name in names(error_data_list)) {
    data <- error_data_list[[error_name]]
    
    # Get all segments (excluding seg = 0)
    segments <- data %>% filter(seg != 0)
    
    if (nrow(segments) > 0) {
      # Split by segment ID
      seg_data <- split(segments, segments$seg)
      
      # Initialize row for this error type
      row_data <- data.frame(
        Error_type = error_name,
        stringsAsFactors = FALSE
      )
      
      # Calculate Gap-1 (points before first segment)
      first_seg_start <- min(which(data$seg == 1))
      gap_1 <- first_seg_start - 1
      row_data$Gap_1 <- gap_1
      
      # Process each segment and calculate gaps
      max_segs <- max(segments$seg)
      
      for (i in 1:max_segs) {
        # Segment count
        if (i %in% names(seg_data)) {
          seg_count <- nrow(seg_data[[as.character(i)]])
          row_data[[paste0("Segment_", i, "_count")]] <- seg_count
        } else {
          row_data[[paste0("Segment_", i, "_count")]] <- 0
        }
        
        # Gap after this segment (if not the last segment)
        if (i < max_segs) {
          current_seg_end <- max(which(data$seg == i))
          next_seg_start <- min(which(data$seg == (i + 1)))
          gap <- next_seg_start - current_seg_end - 1
          row_data[[paste0("Gap_", i, "_", i+1)]] <- gap
        }
      }
      
      # Calculate final gap (after last segment to end)
      last_seg_end <- max(which(data$seg == max_segs))
      final_gap <- nrow(data) - last_seg_end
      row_data[[paste0("Gap_", max_segs, "_end")]] <- final_gap
      
      summary_list[[error_name]] <- row_data
    }
  }
  
  # Combine all rows
  summary_table <- do.call(rbind, summary_list)
  rownames(summary_table) <- NULL
  
  # Add dataset identifier
  summary_table <- summary_table %>%
    mutate(Dataset = dataset_name, .before = Error_type)
  
  return(summary_table)
}

# ---- Create summary tables for both datasets ----
train_summary <- create_error_summary_table(train_error_data, "Training Set")
test_summary <- create_error_summary_table(test_error_data, "Test Set")

# ---- Combine and display the complete summary table ----
complete_summary <- rbind(train_summary, test_summary)

cat("\n=== Error Data Summary Table ===\n")
print(complete_summary)

# ===========================
# Step 4: Moving Quantile Model evaluation and parameter optimization
# ===========================

# ----  Detect consecutive points beyond control limits ----
detect_consecutive_alarms <- function(mq_values, upper_limit, lower_limit, consecutive_points, error_direction) {
  n <- length(mq_values)
  alarms <- rep(0, n)
  
  # Initialize tracking variables
  consecutive_count <- 0
  beyond_limit <- rep(FALSE, n)
  
  # Determine which points are beyond limits based on error direction
  if (error_direction == "decrease") {
    beyond_limit <- !is.na(mq_values) & mq_values < lower_limit
  } else if (error_direction == "increase") {
    beyond_limit <- !is.na(mq_values) & mq_values > upper_limit
  } else {  # both directions
    beyond_limit <- !is.na(mq_values) & (mq_values < lower_limit | mq_values > upper_limit)
  }
  
  # Track consecutive points and trigger alarms
  for (i in 1:n) {
    if (beyond_limit[i]) {
      consecutive_count <- consecutive_count + 1
      # If we reach the required consecutive points, trigger alarm for all points in this sequence
      if (consecutive_count >= consecutive_points) {
        # Mark all points in the current consecutive sequence as alarms
        start_idx <- max(1, i - consecutive_count + 1)
        alarms[start_idx:i] <- 1
      }
    } else {
      consecutive_count <- 0  # Reset counter when point is within limits
    }
  }
  
  return(alarms)
}

# ---- Function to Calculate MNPed ----
calculate_median_success <- function(data) {
  # First, filter out segments where seg is 0.
  data_filtered <- data %>% filter(seg != 0)
  # Split the filtered data by segment ID
  segment_success <- sapply(split(data_filtered, data_filtered$seg), function(segment) {
    # If an alarm (label == 1) is detected within this specific error segment
    if (any(segment$label == 1, na.rm = TRUE)) {
      # Get the index of the first detected alarm within this segment
      first_detected <- which(segment$label == 1)[1]
      # Count the number of error points that occurred *before* the first detection
      return(first_detected - 1)
    } else {
      # If no detection occurs throughout this error segment,
      # count all its points as undetected
      return(nrow(segment))
    }
  })
  # Compute the median of these 'undetected points' counts across all remaining error segments.
  return(median(segment_success, na.rm = TRUE))
}

# ---- Function to Apply Quantile-based Truncation Limits  ----
apply_quantile_truncation_limits <- function(data_vector, tl_factor) {
  # Check for no truncation case
  if (is.null(tl_factor) || tl_factor == 0 || tl_factor == Inf) {
    cat("No truncation applied - using all original data\n")
    return(data_vector)
  }
  
  # Calculate quantiles based on tl_factor
  if (tl_factor == 0.02) {
    # 1% and 99% quantiles
    lower_quantile <- 0.01
    upper_quantile <- 0.99
  } else if (tl_factor == 0.05) {
    # 2.5% and 97.5% quantiles
    lower_quantile <- 0.025
    upper_quantile <- 0.975
  } else if (tl_factor == 0.1) {
    # 5% and 95% quantiles
    lower_quantile <- 0.05
    upper_quantile <- 0.95
  } else {
    # Invalid tl_factor value
    stop("Invalid tl_factor value. Expected: 0 (no truncation), 0.02, 0.05, 0.1, or Inf")
  }
  
  # Calculate quantile-based bounds
  lower_bound <- quantile(data_vector, lower_quantile, na.rm = TRUE)
  upper_bound <- quantile(data_vector, upper_quantile, na.rm = TRUE)
  
  # Create result vector
  result <- data_vector
  
  # Replace values below lower bound with lower bound
  result[data_vector < lower_bound & !is.na(data_vector)] <- lower_bound
  
  # Replace values above upper bound with upper bound  
  result[data_vector > upper_bound & !is.na(data_vector)] <- upper_bound
  
  # Count how many values were truncated
  lower_truncated <- sum(data_vector < lower_bound & !is.na(data_vector), na.rm = TRUE)
  upper_truncated <- sum(data_vector > upper_bound & !is.na(data_vector), na.rm = TRUE)
  total_truncated <- lower_truncated + upper_truncated
  
  cat("Applied quantile-based truncation with factor:", tl_factor, "\n")
  cat("Lower quantile (", lower_quantile*100, "%):", round(lower_bound, 4), 
      ", Upper quantile (", upper_quantile*100, "%):", round(upper_bound, 4), "\n")
  cat("Truncated", lower_truncated, "values to lower bound and", upper_truncated, "values to upper bound\n")
  cat("Total truncated:", total_truncated, "out of", length(data_vector), "values (", 
      round(total_truncated/length(data_vector)*100, 2), "%)\n")
  
  return(result)
}

# ---- Function to Calculate Moving Quantile ----
calculate_moving_quantile <- function(data_vector, window_size, quantile_level) {
  n <- length(data_vector)
  mq <- numeric(n)
  
  # For the first window_size-1 points, use expanding window
  for (i in 1:min(window_size-1, n)) {
    valid_data <- data_vector[1:i]
    valid_data <- valid_data[!is.na(valid_data)]
    if (length(valid_data) > 0) {
      mq[i] <- quantile(valid_data, quantile_level, na.rm = TRUE)
    } else {
      mq[i] <- NA
    }
  }
  
  # For the rest, use rolling window
  if (n >= window_size) {
    for (i in window_size:n) {
      window_data <- data_vector[(i - window_size + 1):i]
      valid_data <- window_data[!is.na(window_data)]
      if (length(valid_data) > 0) {
        mq[i] <- quantile(valid_data, quantile_level, na.rm = TRUE)
      } else {
        mq[i] <- mq[i-1]  # Keep previous value if all are NA
      }
    }
  }
  
  return(mq)
}

# ---- Function to Count Consecutive Alarm Events ----
count_consecutive_alarms <- function(data) {
  # Only consider normal data points (where error == 0)
  normal_indices <- which(data$error == 0)
  
  if (length(normal_indices) == 0) {
    return(0)
  }
  
  # Get label2 values for normal data points
  labels <- data$label2[normal_indices]
  
  # Count alarm events by detecting start of consecutive alarm sequences
  alarm_events <- 0
  in_alarm <- FALSE
  
  for (i in seq_along(labels)) {
    if (!is.na(labels[i]) && labels[i] == 1) {
      if (!in_alarm) {
        # Start of new alarm event
        alarm_events <- alarm_events + 1
        in_alarm <- TRUE
      }
    } else {
      # End of alarm event
      in_alarm <- FALSE
    }
  }
  
  return(alarm_events)
}

# ---- Function to Evaluate Moving Quantile Model ----
evaluate_mq_model <- function(data, window_size, quantile_level, a, b, tl, consecutive_points, errorname, return_data = FALSE) {
  library(ggplot2)
  
  # Apply truncation limits to training data using transformed values
  train_truncated <- train
  train_truncated$result_truncated <- apply_quantile_truncation_limits(train$result_transformed, tl)
  
  # Calculate Moving Quantile for training data
  valid_indices <- !is.na(train_truncated$result_truncated)
  if (sum(valid_indices) > 0) {
    train_truncated$mq <- calculate_moving_quantile(train_truncated$result_truncated, window_size, quantile_level)
    
    # Calculate median and MAD of Moving Quantile
    median_mq <- median(train_truncated$mq, na.rm = TRUE)
    mad_mq <- mad(train_truncated$mq, na.rm = TRUE)  # MAD (Median Absolute Deviation)
    
    cat("Training MQ statistics - Median:", round(median_mq, 4), 
        ", MAD:", round(mad_mq, 4), ", Window Size:", window_size, ", QL:", quantile_level, "\n")
  } else {
    stop("No valid data points after truncation in training set")
  }
  
  # Define upper (UL) and lower (LL) control limits using median and MAD
  UL <- median_mq + a * mad_mq
  LL <- median_mq - b * mad_mq
  
  cat("Control limits - UL:", round(UL, 4), ", LL:", round(LL, 4), "\n")
  
  # Apply truncation limits to test data using transformed values
  data_truncated <- data
  data_truncated$result_original <- data$result  # Keep original for comparison
  data_truncated$result_truncated <- apply_quantile_truncation_limits(data$result_transformed, tl)
  
  # Calculate Moving Quantile for test data
  data_truncated$mq <- calculate_moving_quantile(data_truncated$result_truncated, window_size, quantile_level)
  
  # Determine alarm detection based on consecutive points rule
  if (grepl("decrease", errorname)) {
    data_truncated$label <- detect_consecutive_alarms(
      data_truncated$mq, UL, LL, consecutive_points, "decrease"
    )
  } else {
    data_truncated$label <- detect_consecutive_alarms(
      data_truncated$mq, UL, LL, consecutive_points, "increase"
    )
  }
  
  # For label2, detect alarms in both directions
  data_truncated$label2 <- detect_consecutive_alarms(
    data_truncated$mq, UL, LL, consecutive_points, "both"
  )
  
  # Copy labels back to original data structure
  data$mq <- data_truncated$mq
  data$label <- data_truncated$label
  data$label2 <- data_truncated$label2
  data$UL <- UL  # Add control limits for reference
  data$LL <- LL
  data$median_mq <- median_mq  # Store median for reference
  data$mad_mq <- mad_mq        # Store MAD for reference
  
  # Filter non-error segments and split data by segment
  data_split <- split(data, data$seg)
  data_split <- Filter(function(segment) any(segment$seg != 0), data_split)
  
  # Compute sensitivity (true positive rate)
  sensitivity <- mean(sapply(data_split, function(segment) {
    error_rows <- segment[segment$error == 1, ]
    true_positives <- sum(error_rows$label == 1, na.rm = TRUE)
    total_errors <- nrow(error_rows)
    if (total_errors == 0) {
      return(NA)
    } else {
      return(true_positives / total_errors)
    }
  }), na.rm = TRUE)
  
  # Compute false positive rate
  false_positive_events <- count_consecutive_alarms(data)
  false_positive_rate <- false_positive_events / sum(data$error == 0, na.rm = TRUE)
  
  # Compute MNPed
  median_success <- calculate_median_success(data)
  
  # Compute ME-Score
  sensitivity_specificity_diff <- 0.0005 * sensitivity + 0.999 * (1 - false_positive_rate)
  
  # Compute sigmoid-based penalty factor
  sigmoid_success <- 1 / (1 + exp(-0.05 * (median_success - 101)))
  
  # Compute final ME-Score
  ME_Score <- sensitivity_specificity_diff - 0.0005 * sigmoid_success
  
  # Return results
  if (return_data) {
    # Return both performance metrics and updated data
    return(list(
      performance = data.frame(window_size = window_size, quantile_level = quantile_level, a = a, b = b, tl = tl, consecutive_points = consecutive_points,
                               ME_Score = ME_Score, sensitivity = sensitivity, false_positive_rate = false_positive_rate, 
                               median_success = median_success, median_mq = median_mq, mad_mq = mad_mq),
      updated_data = data
    ))
  } else {
    # Return only performance metrics (original behavior)
    return(data.frame(window_size = window_size, quantile_level = quantile_level, a = a, b = b, tl = tl, consecutive_points = consecutive_points,
                      ME_Score = ME_Score, sensitivity = sensitivity, false_positive_rate = false_positive_rate, 
                      median_success = median_success, median_mq = median_mq, mad_mq = mad_mq))
  }
}

# ---- Function to Update Error Datasets with Moving Quantile Labels ----
update_error_data_with_mq_labels <- function(error_data_list, window_size, quantile_level, a, b, tl, consecutive_points) {
  cat("Updating error datasets with Moving Quantile detection labels...\n")
  
  updated_error_data <- list()
  
  for (i in seq_along(error_data_list)) {
    error_name <- names(error_data_list)[i]
    cat("Processing:", error_name, "\n")
    
    # Apply Moving Quantile model and get updated data
    result <- evaluate_mq_model(
      data = error_data_list[[i]], 
      window_size = window_size, 
      quantile_level = quantile_level,
      a = a, 
      b = b, 
      tl = tl, 
      consecutive_points = consecutive_points,
      errorname = error_name, 
      return_data = TRUE
    )
    
    # Store the updated data with labels
    updated_error_data[[error_name]] <- result$updated_data
  }
  
  cat("All error datasets updated with Moving Quantile labels.\n")
  return(updated_error_data)
}

# ---- Define Search Parameters for Moving Quantile Model Optimization----
window_size_values <- c(3, 5, 7, 10, 15, 20, 25, 30)     # Moving quantile window sizes
quantile_level_values <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)  # Quantile levels (QL)
a_values <- c(1.64, 1.96, 3)                              # Control limit factor for upper limit
b_values <- c(1.64, 1.96, 3)                              # Control limit factor for lower limit
tl_values <- c(0, 0.02, 0.05, 0.1)                        # 0=no truncation, 0.02=1%/99%, 0.05=2.5%/97.5%, 0.1=5%/95%
consecutive_points_values <- c(1, 5, 10)                  # Consecutive points required for alarm

# ---- Parallel Processing Setup for Moving Quantile ----
library(parallel)

num_cores <- detectCores() - 2  # Reserve two cores for system processes
cl <- makeCluster(num_cores)

# Export necessary variables and functions to parallel cluster
clusterExport(cl, varlist = c("train_error_data", "window_size_values", "quantile_level_values", "a_values", "b_values", 
                              "tl_values", "consecutive_points_values", "evaluate_mq_model", 
                              "calculate_moving_quantile", "calculate_median_success", "apply_quantile_truncation_limits", 
                              "train", "count_consecutive_alarms", "detect_consecutive_alarms"))
clusterEvalQ(cl, {
  library(dplyr)
})

# Record start time
start_time <- Sys.time()

# ---- Parallel Execution of Moving Quantile Parameter Optimization ----
results_list <- parLapply(cl, 1:length(train_error_data), function(i) {
  df <- train_error_data[[i]]  # Retrieve respective dataset
  local_res_list <- list()  
  
  # Iterate over all parameter combinations (window_size, quantile_level, a, b, tl, consecutive_points)
  for (window_size in window_size_values) {
    for (quantile_level in quantile_level_values) {
      for (a in a_values) {
        for (b in b_values) {
          for (tl in tl_values) {
            for (consecutive_points in consecutive_points_values) {
              tryCatch({
                res <- evaluate_mq_model(df, window_size, quantile_level, a, b, tl, consecutive_points, 
                                         errorname = names(train_error_data)[i])
                res$error_type <- names(train_error_data)[i]  # Log error type
                local_res_list[[length(local_res_list) + 1]] <- res  # Store result
              }, error = function(e) {
                # Log error but continue processing
                cat("Error in parameter combination window_size=", window_size, ", QL=", quantile_level, ", a=", a, ", b=", b, 
                    ", tl=", tl, ", consecutive_points=", consecutive_points, ": ", e$message, "\n")
              })
            }
          }
        }
      }
    }
  }
  return(local_res_list)  # Return results for current dataset
})

# Record end time
end_time <- Sys.time()

# Compute and print execution time
elapsed_time <- end_time - start_time
print(paste("Execution time:", elapsed_time))

# Close parallel cluster
stopCluster(cl)

# ---- Aggregate Results ----
results_df <- do.call(rbind, unlist(results_list, recursive = FALSE))

# ---- Compute Mean Statistics for Parameter Combinations ----
grouped_data <- results_df %>%
  group_by(window_size, quantile_level, a, b, tl, consecutive_points) %>%
  summarise(
    ME_Score = mean(ME_Score, na.rm = TRUE),
    sensitivity = mean(sensitivity, na.rm = TRUE),
    false_positive_rate = mean(false_positive_rate, na.rm = TRUE),
    median_success = mean(median_success, na.rm = TRUE),
    median_mq = mean(median_mq, na.rm = TRUE),
    mad_mq = mean(mad_mq, na.rm = TRUE),
    .groups = 'drop'
  )

# ---- Select Optimal Parameters ----
ranked_rows <- grouped_data %>% arrange(desc(ME_Score)) %>% head(3)
selected_row <- ranked_rows[which.max(ranked_rows$sensitivity), ]

# ---- Display Optimal Parameters ----
cat("\n=== Optimal Moving Quantile Parameters (Table Format) ===\n")

optimal_param_table <- data.frame(
  Window_Size = selected_row$window_size,
  Quantile_Level = selected_row$quantile_level,
  A = selected_row$a,
  B = selected_row$b,
  TL = selected_row$tl,
  Consecutive_Points = selected_row$consecutive_points,
  ME_Score = selected_row$ME_Score,
  Sensitivity = selected_row$sensitivity,
  False_Positive_Rate = selected_row$false_positive_rate,
  MNPed = selected_row$median_success,
  Median_MQ = selected_row$median_mq,
  MAD_MQ = selected_row$mad_mq
)

print(optimal_param_table)

# ===========================
# Step 5: Moving Quantile Model Performance Validation on Validation Set
# ===========================

cat("\n=== Step 5: Moving Quantile Model Performance Validation on Validation Set ===\n")
cat("Using optimal parameters from training to evaluate performance on test set...\n\n")

# ---- Display Optimal Parameters ----
cat("Optimal Moving Quantile Parameters from Step 4:\n")
print(optimal_param_table)

# Extract optimal parameters
window_size_opt <- optimal_param_table$Window_Size
quantile_level_opt <- optimal_param_table$Quantile_Level
a_opt <- optimal_param_table$A
b_opt <- optimal_param_table$B
tl_opt <- optimal_param_table$TL
consecutive_points_opt <- optimal_param_table$Consecutive_Points

cat("\nApplying parameters: window_size =", window_size_opt, ", QL =", quantile_level_opt, ", a =", a_opt, 
    ", b =", b_opt, ", tl =", tl_opt, ", consecutive_points =", consecutive_points_opt, "\n\n")

# ---- Evaluate Moving Quantile Model on Test Set (Validation) ----
cat("Evaluating Moving Quantile model performance on test set...\n")

# Apply optimal parameters to each error type in test set
test_results_list <- lapply(names(test_error_data), function(errorname) {
  cat("Processing error type:", errorname, "...\n")
  
  df <- test_error_data[[errorname]]
  res <- evaluate_mq_model(df, window_size_opt, quantile_level_opt, a_opt, b_opt, 
                           tl_opt, consecutive_points_opt, 
                           errorname = errorname)
  res$error_type <- errorname
  return(res)
})

# Combine all test results
test_results_df <- do.call(rbind, test_results_list)

# ---- Calculate Average Performance on Test Set ----
avg_test_performance <- test_results_df %>%
  summarise(
    ME_Score = mean(ME_Score, na.rm = TRUE),
    sensitivity = mean(sensitivity, na.rm = TRUE),
    false_positive_rate = mean(false_positive_rate, na.rm = TRUE),
    median_success = mean(median_success, na.rm = TRUE),
    median_mq = mean(median_mq, na.rm = TRUE),
    mad_mq = mean(mad_mq, na.rm = TRUE),
    .groups = 'drop'
  )

cat("\n=== Test Set Performance Summary (Moving Quantile) ===\n")
test_summary_table <- data.frame(
  Metric = c("ME_Score", "Sensitivity", "False_Positive_Rate", "MNPed", "Median_MQ", "MAD_MQ"),
  Value = c(
    round(avg_test_performance$ME_Score, 4),
    round(avg_test_performance$sensitivity, 4),
    round(avg_test_performance$false_positive_rate, 4),
    round(avg_test_performance$median_success, 2),
    round(avg_test_performance$median_mq, 4),
    round(avg_test_performance$mad_mq, 4)
  )
)
print(test_summary_table)

# ---- Detailed Results by Error Type ----
cat("\n=== Detailed Test Results by Error Type (Moving Quantile) ===\n")
detailed_test_results <- test_results_df %>%
  select(error_type, ME_Score, sensitivity, false_positive_rate, median_success, consecutive_points, median_mq, mad_mq) %>%
  mutate(
    ME_Score = round(ME_Score, 4),
    sensitivity = round(sensitivity, 4),
    false_positive_rate = round(false_positive_rate, 4),
    median_success = round(median_success, 2),
    median_mq = round(median_mq, 4),
    mad_mq = round(mad_mq, 4)
  )
print(detailed_test_results)

# ---- Training vs Test Performance Comparison ----
cat("\n=== Training vs Test Performance Comparison (Moving Quantile) ===\n")

# Get training performance for optimal parameters
train_performance <- grouped_data %>%
  filter(
    window_size == window_size_opt,
    quantile_level == quantile_level_opt,
    a == a_opt,
    b == b_opt,
    tl == tl_opt,
    consecutive_points == consecutive_points_opt
  )

# Create comparison table
performance_comparison <- data.frame(
  Dataset = c("Training_Set", "Test_Set"),
  ME_Score = c(
    round(train_performance$ME_Score, 4),
    round(avg_test_performance$ME_Score, 4)
  ),
  Sensitivity = c(
    round(train_performance$sensitivity, 4),
    round(avg_test_performance$sensitivity, 4)
  ),
  False_Positive_Rate = c(
    round(train_performance$false_positive_rate, 4),
    round(avg_test_performance$false_positive_rate, 4)
  ),
  MNPed = c(
    round(train_performance$median_success, 2),
    round(avg_test_performance$median_success, 2)
  ),
  Median_MQ = c(
    round(train_performance$median_mq, 4),
    round(avg_test_performance$median_mq, 4)
  ),
  MAD_MQ = c(
    round(train_performance$mad_mq, 4),
    round(avg_test_performance$mad_mq, 4)
  )
)

print(performance_comparison)

# ---- Apply Optimal Parameters to Update Training Error Data ----
cat("\n=== Updating Training Error Data with Optimal Moving Quantile Labels ===\n")
train_error_data_with_labels <- update_error_data_with_mq_labels(
  error_data_list = train_error_data,
  window_size = window_size_opt,
  quantile_level = quantile_level_opt,
  a = a_opt,
  b = b_opt,
  tl = tl_opt,
  consecutive_points = consecutive_points_opt
)

# ---- Apply Optimal Parameters to Update Test Error Data ----
cat("\n=== Updating Test Error Data with Optimal Moving Quantile Labels ===\n")
test_error_data_with_labels <- update_error_data_with_mq_labels(
  error_data_list = test_error_data,
  window_size = window_size_opt,
  quantile_level = quantile_level_opt,
  a = a_opt,
  b = b_opt,
  tl = tl_opt,
  consecutive_points = consecutive_points_opt
)

# ---- Visualization of Test Results ----
library(ggplot2)

# Set error type order
error_type_order <- c(
  "error_decrease_90", "error_decrease_70", "error_decrease_50",
  "error_decrease_30", "error_decrease_10",
  "error_increase_10", "error_increase_30",
  "error_increase_50", "error_increase_70", "error_increase_90"
)

test_results_df$error_type <- factor(test_results_df$error_type, 
                                     levels = error_type_order, ordered = TRUE)

# 1. MNPed Line Plot for Test Set
pp1 <- ggplot(test_results_df, aes(x = error_type, y = median_success)) +
  geom_line(aes(group = 1), color = "orange", size = 1.2) +
  geom_point(color = "orange", size = 3) +
  labs(
    title = paste("Moving Quantile Test Set: MNPed Performance (Window Size =", window_size_opt, ", QL =", quantile_level_opt, ", CP =", consecutive_points_opt, ")"),
    x = "Error Type",
    y = "MNPed (Median Number of Positive Error Detections)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

# 2. Sensitivity Bar Chart for Test Set
pp2 <- ggplot(test_results_df, aes(x = error_type, y = sensitivity)) +
  geom_bar(stat = "identity", fill = "#1E88E5", alpha = 0.8) +
  geom_text(aes(label = round(sensitivity, 3)), vjust = -0.3, size = 3) +
  labs(
    title = paste("Moving Quantile Test Set: Sensitivity Performance (Window Size =", window_size_opt, ", QL =", quantile_level_opt, ", CP =", consecutive_points_opt, ")"),
    x = "Error Type",
    y = "Sensitivity (True Positive Rate)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(test_results_df$sensitivity, na.rm = TRUE) * 1.1)

# 3. False Positive Rate Line Plot for Test Set
pp3 <- ggplot(test_results_df, aes(x = error_type, y = false_positive_rate)) +
  geom_line(aes(group = 1), color = "red", size = 1.2) +
  geom_point(color = "red", size = 3) +
  labs(
    title = paste("Moving Quantile Test Set: False Positive Rate (Window Size =", window_size_opt, ", QL =", quantile_level_opt, ", CP =", consecutive_points_opt, ")"),
    x = "Error Type",
    y = "False Positive Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

# Print plots
print(pp1)
print(pp2)
print(pp3)

# ---- Training Set Visualization ----
# Get training performance for optimal parameters
train_performance_detailed <- results_df %>%
  filter(
    window_size == window_size_opt,
    quantile_level == quantile_level_opt,
    a == a_opt,
    b == b_opt,
    tl == tl_opt,
    consecutive_points == consecutive_points_opt
  )

# Set error type order for training results
train_performance_detailed$error_type <- factor(train_performance_detailed$error_type, 
                                                levels = error_type_order, ordered = TRUE)

# 4. MNPed Line Plot for Training Set
pp4 <- ggplot(train_performance_detailed, aes(x = error_type, y = median_success)) +
  geom_line(aes(group = 1), color = "orange", size = 1.2) +
  geom_point(color = "orange", size = 3) +
  labs(
    title = paste("Moving Quantile Training Set: MNPed Performance (Window Size =", window_size_opt, ", QL =", quantile_level_opt, ", CP =", consecutive_points_opt, ")"),
    x = "Error Type",
    y = "MNPed (Median Number of Positive Error Detections)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

# 5. Sensitivity Bar Chart for Training Set
pp5 <- ggplot(train_performance_detailed, aes(x = error_type, y = sensitivity)) +
  geom_bar(stat = "identity", fill = "#1E88E5", alpha = 0.8) +
  geom_text(aes(label = round(sensitivity, 3)), vjust = -0.3, size = 3) +
  labs(
    title = paste("Moving Quantile Training Set: Sensitivity Performance (Window Size =", window_size_opt, ", QL =", quantile_level_opt, ", CP =", consecutive_points_opt, ")"),
    x = "Error Type",
    y = "Sensitivity (True Positive Rate)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  ) +
  ylim(0, max(train_performance_detailed$sensitivity, na.rm = TRUE) * 1.1)

# 6. False Positive Rate Line Plot for Training Set
pp6 <- ggplot(train_performance_detailed, aes(x = error_type, y = false_positive_rate)) +
  geom_line(aes(group = 1), color = "red", size = 1.2) +
  geom_point(color = "red", size = 3) +
  labs(
    title = paste("Moving Quantile Training Set: False Positive Rate (Window Size =", window_size_opt, ", QL =", quantile_level_opt, ", CP =", consecutive_points_opt, ")"),
    x = "Error Type",
    y = "False Positive Rate"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

# Print training plots
print(pp4)
print(pp5)
print(pp6)

# ---- Control Chart Function for Moving Quantile ----
create_mq_chart <- function(data, error_type, dataset_name, chart_number) {
  data_plot <- data %>%
    arrange(test_time) %>%
    mutate(
      time_index = row_number(),  
      point_color = ifelse(error == 1, "Error", "Normal")  
    )
  
  UL_value <- unique(data_plot$UL)[1]
  LL_value <- unique(data_plot$LL)[1]
  median_value <- unique(data_plot$median_mq)[1]
  
  p <- ggplot(data_plot, aes(x = time_index)) +
    geom_line(aes(y = mq), color = "black", size = 0.8) +
    geom_point(aes(y = mq, color = point_color), size = 1.5, alpha = 0.7) +
    geom_hline(yintercept = UL_value, linetype = "dashed", color = "darkgreen", size = 1) +
    geom_hline(yintercept = LL_value, linetype = "dashed", color = "darkgreen", size = 1) +
    geom_hline(yintercept = median_value, linetype = "solid", color = "blue", size = 0.8, alpha = 0.7) +
    annotate("text", x = max(data_plot$time_index) * 0.95, y = UL_value, 
             label = paste("UL =", round(UL_value, 3)), 
             vjust = -0.5, color = "darkgreen", size = 3.5) +
    annotate("text", x = max(data_plot$time_index) * 0.95, y = LL_value, 
             label = paste("LL =", round(LL_value, 3)), 
             vjust = 1.5, color = "darkgreen", size = 3.5) +
    annotate("text", x = max(data_plot$time_index) * 0.05, y = median_value, 
             label = paste("Median =", round(median_value, 3)), 
             vjust = -0.5, color = "blue", size = 3.5) +
    scale_color_manual(values = c("Error" = "red", "Normal" = "blue"), name = "Point Type") +
    labs(
      title = paste("Moving Quantile Control Chart", chart_number, "-", dataset_name, "Set:", error_type, 
                    "\n(Window=", window_size_opt, ", QL=", quantile_level_opt, ", a=", a_opt, ", b=", b_opt, 
                    ", TL=", tl_opt, ", CP=", consecutive_points_opt, ")"),
      x = "Time Index (Sequential Order)",
      y = "Moving Quantile Value"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      legend.position = "right",
      panel.grid.minor = element_blank()
    )
  
  return(p)
}

# ---- Generate and Print Charts ----
error_types <- c("error_decrease_10", "error_decrease_30", "error_decrease_50", 
                 "error_decrease_70", "error_decrease_90", "error_increase_10", 
                 "error_increase_30", "error_increase_50", "error_increase_70", 
                 "error_increase_90")

datasets <- list(
  list(data = train_error_data_with_labels, name = "Training"),
  list(data = test_error_data_with_labels, name = "Test")
)

chart_counter <- 1

for (dataset in datasets) {
  for (error_type in error_types) {
    chart_name <- paste0("p", chart_counter)
    
    # Create chart
    plot_obj <- create_mq_chart(dataset$data[[error_type]], error_type, dataset$name, chart_name)
    
    # Assign to global environment
    assign(chart_name, plot_obj, envir = .GlobalEnv)
    
    # Print chart
    print(plot_obj)
    
    # Save chart
    dir.create("outputMQ", showWarnings = FALSE)
    filename <- paste0("outputMQ/", chart_name, "_", tolower(dataset$name), "_", error_type, ".png")
    ggsave(filename, plot_obj, width = 10, height = 6, dpi = 300)
    
    chart_counter <- chart_counter + 1
  }
}

# ---- Save Results ----
cat("\n=== Saving Moving Quantile Evaluation Results ===\n")

# Create outputMQ directory if it doesn't exist
dir.create("outputMQ", showWarnings = FALSE)

# 1. Save error segment summary table
write.csv(complete_summary, "outputMQ/error_segments_summary.csv", row.names = FALSE)
cat("✅ Error segment summary saved to: outputMQ/error_segments_summary.csv\n")

# 2. Save raw training evaluation results (all parameter combinations) 
write.csv(results_df, "outputMQ/mq_training_performance.csv", row.names = FALSE)
cat("Moving Quantile training performance (all parameter combinations) saved to: outputMQ/mq_training_performance.csv\n")

# 3. Save aggregated mean performance summary (across 10 error types) 
write.csv(grouped_data, "outputMQ/mq_training_performance_summary.csv", row.names = FALSE)
cat("Moving Quantile training performance summary (mean across error types) saved to: outputMQ/mq_training_performance_summary.csv\n")

# 4. Save detailed test results per parameter 
write.csv(test_results_df, "outputMQ/test_results_detailed_mq.csv", row.names = FALSE)
cat("Detailed test results saved to: outputMQ/test_results_detailed_mq.csv\n")

# 5. Save training vs test comparison table 
write.csv(performance_comparison, "outputMQ/train_vs_test_comparison_mq.csv", row.names = FALSE)
cat("Training vs test comparison saved to: outputMQ/train_vs_test_comparison_mq.csv\n")

# 6. Save optimal parameters table
write.csv(optimal_param_table, "outputMQ/optimal_parameters.csv", row.names = FALSE)
cat("Optimal parameters saved to: outputMQ/optimal_parameters.csv\n")

# Save plots
ggsave("outputMQ/histogram_original_result_plot.png", plot = pp_original, width = 8, height = 5, dpi = 300)
ggsave("outputMQ/histogram_transformed_result_plot.png", plot = pp_transformed, width = 8, height = 5, dpi = 300)
ggsave("outputMQ/histogram_clean_result_plot.png", plot = pp_clean, width = 8, height = 5, dpi = 300)
ggsave("outputMQ/test_mnped_plot_mq.png", pp1, width = 12, height = 8, dpi = 300)
ggsave("outputMQ/test_sensitivity_plot_mq.png", pp2, width = 12, height = 8, dpi = 300)
ggsave("outputMQ/test_fpr_plot_mq.png", pp3, width = 12, height = 8, dpi = 300)
# Save training plots
ggsave("outputMQ/training_mnped_plot_mq.png", pp4, width = 12, height = 8, dpi = 300)
ggsave("outputMQ/training_sensitivity_plot_mq.png", pp5, width = 12, height = 8, dpi = 300)
ggsave("outputMQ/training_fpr_plot_mq.png", pp6, width = 12, height = 8, dpi = 300)

