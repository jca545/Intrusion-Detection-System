library(ggbiplot)
library(depmixS4)
library(lubridate)
library(dplyr)
library(ggplot2)
library(readr)
library(patchwork)  # For multi-plot layouts
library(tidyr)
library(stats)      # For PCA

###############################################################################
# 1) Load & Preprocess the Data
###############################################################################

# Load the dataset from text file
data_raw <- read_csv(
  file = "TermProjectData.txt",
  na = c("?", "NA", "")
)

# Convert Date and Time to DateTime
# If this returns an error, restart your program and try again
data_raw <- data_raw %>%
  mutate(DateTime = dmy_hms(paste(Date, Time))) %>%
  select(-Date, -Time)

# Remove NA values
data_clean <- na.omit(data_raw)

# Define feature columns
features <- c(
  "Global_active_power", 
  "Global_reactive_power", 
  "Voltage", 
  "Global_intensity",
  "Sub_metering_1", 
  "Sub_metering_2", 
  "Sub_metering_3"
)



# Split into training (first 3 years) and testing (4th year)
train_data <- data_clean %>% filter(year(DateTime) <= 2008)
test_data <- data_clean %>% filter(year(DateTime) == 2009)

# Compute mean and standard deviation from training data
train_mean <- train_data %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

train_sd <- train_data %>%
  summarise(across(where(is.numeric), sd, na.rm = TRUE))

# Scale training data
train_data_scaled <- train_data %>%
  mutate(across(where(is.numeric), ~ (. - train_mean[[cur_column()]]) / train_sd[[cur_column()]]))

# Scale test data using training mean and standard deviation
test_data_scaled <- test_data %>%
  mutate(across(where(is.numeric), ~ (. - train_mean[[cur_column()]]) / train_sd[[cur_column()]]))



###############################################################################
# 2) PCA & Screen Plot
###############################################################################
pca_res <- prcomp(
  train_data_scaled[features], 
  center = FALSE,
  scale. = FALSE
)

# Sample 3000 rows from pca_data for plotting
sample_indices <- sample(nrow(train_data_scaled), 3000)
pca_data_sample <- train_data_scaled[sample_indices, ]

pca_result_sample <- prcomp(pca_data_sample[, c("Global_active_power", "Global_reactive_power",
                                                "Voltage", "Global_intensity", "Sub_metering_1",
                                                "Sub_metering_2", "Sub_metering_3")], scale. = FALSE, center = FALSE)

ggbiplot(pca_result_sample, choices = c(1,2), 
                     obs.scale = 1, var.scale = 1, alpha = 0.05,
                     ellipse = TRUE, circle = TRUE, varname.color = "red") +
  theme_light() +
  theme(legend.direction = 'horizontal', 
        legend.position = 'top') +
  ggtitle('PCA Biplot: Principal Components 1 to 2') +
  theme(plot.title = element_text(hjust = 0.5))

ggbiplot(pca_result_sample, choices = c(2,3), 
         obs.scale = 1, var.scale = 1, alpha = 0.05,
         ellipse = TRUE, circle = TRUE, varname.color = "red") +
  theme_light() +
  theme(legend.direction = 'horizontal', 
        legend.position = 'top') +
  ggtitle('PCA Biplot: Principal Components 2 to 3') +
  theme(plot.title = element_text(hjust = 0.5))

ggbiplot(pca_result_sample, choices = c(3,4), 
         obs.scale = 1, var.scale = 1, alpha = 0.05,
         ellipse = TRUE, circle = TRUE, varname.color = "red") +
  theme_light() +
  theme(legend.direction = 'horizontal', 
        legend.position = 'top') +
  ggtitle('PCA Biplot: Principal Components 3 to 4') +
  theme(plot.title = element_text(hjust = 0.5))

pca_summary <- summary(pca_res)
print(pca_summary)

loadings <- pca_res$rotation 
prop_variance <- pca_summary$importance[2,]

#replaced top 3 PC selection with variable threshold selection
num_PCs <- which(cumsum(prop_variance) >= 0.8)[1] 
print(num_PCs)
loadings <- loadings[, 1:num_PCs]
prop_variance <- prop_variance[1:num_PCs]

# Weighted loadings calculation
loadings_df <- as.data.frame(loadings)
loadings_df$Variable <- rownames(loadings)

loadings_long <- loadings_df %>%
  gather(key = "PC", value = "Loading", -Variable) %>%
  mutate(Loading = abs(Loading))  # Take the absolute value of each loading

# Calculate the total loading value for each variable
loadings_total <- loadings_long %>%
  group_by(Variable) %>%
  summarise(TotalLoading = sum(Loading)) %>%
  arrange(desc(TotalLoading))

# Reorder the Variable factor based on total loading value
loadings_long$Variable <- factor(loadings_long$Variable, levels = loadings_total$Variable)
ggplot(loadings_long, aes(x = Variable, y = Loading, fill = PC)) +
  geom_bar(stat = "identity") +
  labs(title = "Total Loadings of Features on Primary Principal Components",
       x = "Feature",
       y = "Loading Value") +
  scale_fill_manual(values = c("PC1" = "#4E79A7", "PC2" = "#F28E2B", "PC3" = "#76B7B2", "PC4" = "#E15759")) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme_minimal()

loadings_long_weighted <- loadings_df %>%
  gather(key = "PC", value = "Loading", -Variable) %>%
  mutate(Loading = abs(Loading),
         Weight = Loading * rep(prop_variance^1, each = nrow(loadings_df)))

loadings_total_weighted <- loadings_long_weighted %>%
  group_by(Variable) %>%
  summarise(TotalWeightedLoading = sum(Weight)) %>%
  arrange(desc(TotalWeightedLoading))
print(loadings_total_weighted)

loadings_long_weighted$Variable <- factor(loadings_long_weighted$Variable, levels = loadings_total_weighted$Variable)

ggplot(loadings_long_weighted, aes(x = Variable, y = Weight, fill = PC)) +
  geom_bar(stat = "identity") +
  labs(title = "Total Weighted Loadings of Features on Primary Principal Components",
       x = "Feature",
       y = "Weighted Loading Value") +
  scale_fill_manual(values = c("PC1" = "#4E79A7", "PC2" = "#F28E2B", "PC3" = "#76B7B2", "PC4" = "#E15759")) + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme_minimal()

# Selecting top features based on weighted importance
top_features <- loadings_total_weighted$Variable[1:5] # Adjust number as needed

top_features <- loadings_total_weighted$Variable[1:3]
cat("Top 3 features selected:", paste(top_features, collapse=", "), "\n")

train_data_for_hmm <- train_data_scaled%>% select(DateTime, all_of(top_features))
test_data_for_hmm <- test_data_scaled %>% select(DateTime, all_of(top_features))

###############################################################################
# 3) Select a Time Window and Split Data
###############################################################################

train_data <- train_data_for_hmm 
test_data <- test_data_for_hmm


# Filter for specific time window: Monday, 2AM to 6AM
# (adjust day and hours as needed for your analysis)
train_data <- train_data %>%
  mutate(
    DayOfWeek = wday(DateTime, label=TRUE),
    Hour = hour(DateTime)
  ) %>%
  filter(DayOfWeek == "Mon", Hour >= 2 & Hour < 6)

test_data <- test_data %>%
  mutate(
    DayOfWeek = wday(DateTime, label=TRUE),
    Hour = hour(DateTime)
  ) %>%
  filter(DayOfWeek == "Mon", Hour >= 2 & Hour < 6)

###############################################################################
# 4) HMM Training & Model Selection with Training AND Testing Performance
###############################################################################

# Prepare training data with only the top features from PCA
train_data_for_hmm <- train_data %>% 
  select(all_of(top_features))

# Prepare test data with the same features
test_data_for_hmm <- test_data %>%
  select(all_of(top_features))

# Number of dimensions based on top features
n_dim <- ncol(train_data_for_hmm)

# Initialize results dataframe with columns for both training and testing metrics
results <- data.frame(
  States = integer(), 
  Train_logLik = double(), 
  Train_BIC = double(),
  Train_normLogLik = double(), 
  Train_normBIC = double(),
  Test_logLik = double(),
  Test_normLogLik = double(),
  LogLik_diff = double()  # Difference between train and test norm log-likelihood
)

set.seed(456)

# Model selection loop for state range 4-20
for (nstates in 4:20) {
  tryCatch({
    cat("Training model with", nstates, "states...\n")
    
    # Create and fit training model
    train_mod <- depmix(
      lapply(names(train_data_for_hmm), function(v) as.formula(paste(v, "~ 1"))),
      data = train_data_for_hmm,
      nstates = nstates,
      family = replicate(n_dim, gaussian(), simplify=FALSE)
    )
    
    # Fit model
    train_fitmod <- fit(train_mod, verbose=FALSE)
    
    # Calculate training metrics
    train_ll <- logLik(train_fitmod)
    train_bic <- BIC(train_fitmod)
    
    # Normalize by number of observations
    train_norm_ll <- as.numeric(train_ll) / nrow(train_data_for_hmm)
    train_norm_bic <- train_bic / nrow(train_data_for_hmm)
    
    # Create test model with same structure
    test_mod <- depmix(
      lapply(names(test_data_for_hmm), function(v) as.formula(paste(v, "~ 1"))),
      data = test_data_for_hmm,
      nstates = nstates,
      family = replicate(n_dim, gaussian(), simplify=FALSE)
    )
    
    # Set parameters from trained model
    test_mod <- setpars(test_mod, getpars(train_fitmod))
    
    # Use forwardbackward algorithm for test log-likelihood
    fb_test <- forwardbackward(test_mod)
    test_ll <- fb_test$logLike
    test_norm_ll <- test_ll / nrow(test_data_for_hmm)
    
    # Calculate difference between train and test normalized log-likelihood
    ll_diff <- abs(train_norm_ll - test_norm_ll)
    
    # Store results
    results <- rbind(
      results,
      data.frame(
        States = nstates, 
        Train_logLik = as.numeric(train_ll), 
        Train_BIC = train_bic,
        Train_normLogLik = train_norm_ll,
        Train_normBIC = train_norm_bic,
        Test_logLik = test_ll,
        Test_normLogLik = test_norm_ll,
        LogLik_diff = ll_diff
      )
    )
    
    cat("Completed model with", nstates, "states.\n")
    cat("Train norm LL:", train_norm_ll, "Test norm LL:", test_norm_ll, "Diff:", ll_diff, "\n")
    cat("-----------------------------------------\n")
  },
  error = function(e) {
    cat("Error with", nstates, "states:", e$message, "\n")
  })
}

# Create visualization of results
p1 <- ggplot(results, aes(x = States)) +
  geom_line(aes(y = Train_normLogLik, color = "Training"), linewidth = 1) +
  geom_point(aes(y = Train_normLogLik, color = "Training"), size = 3) +
  geom_line(aes(y = Test_normLogLik, color = "Testing"), linewidth = 1) +
  geom_point(aes(y = Test_normLogLik, color = "Testing"), size = 3) +
  labs(title = "Normalized Log-Likelihood by Number of States",
       y = "Normalized Log-Likelihood",
       color = "Dataset") +
  scale_color_manual(values = c("Training" = "blue", "Testing" = "red")) +
  theme_bw()

p2 <- ggplot(results, aes(x = States, y = LogLik_diff)) +
  geom_line(color = "purple", linewidth = 1) +
  geom_point(color = "purple", size = 3) +
  labs(title = "Train-Test Log-Likelihood Difference by Number of States", 
       y = "Absolute Difference") +
  theme_bw()

p3 <- ggplot(results, aes(x = States, y = Train_normBIC)) +
  geom_line(color = "darkgreen", linewidth = 1) +
  geom_point(color = "darkgreen", size = 3) +
  labs(title = "Normalized BIC by Number of States", 
       y = "Normalized BIC") +
  theme_bw()

# Display plots
print(p1)
print(p2)
print(p3)
# Or use patchwork for combined view
combined_plot <- (p1 / p2 / p3) + plot_layout(guides = "collect")
print(combined_plot)

# Find best model based on a balanced criterion
# Low difference between train and test log-likelihood indicates good generalization
# High test log-likelihood indicates good fit to unseen data
results$Combined_Score <- results$Test_normLogLik - (results$LogLik_diff * 2)

best_model_idx <- which.max(results$Combined_Score)
best_nstates <- results$States[best_model_idx]

cat("\n========= MODEL SELECTION RESULTS =========\n")
cat("Best model has", best_nstates, "states\n")
cat("Training normalized log-likelihood:", results$Train_normLogLik[best_model_idx], "\n")
cat("Testing normalized log-likelihood:", results$Test_normLogLik[best_model_idx], "\n")
cat("Train-Test difference:", results$LogLik_diff[best_model_idx], "\n")
cat("Normalized BIC:", results$Train_normBIC[best_model_idx], "\n")
cat("Combined score:", results$Combined_Score[best_model_idx], "\n")


###############################################################################
# 5) Test the Selected HMM Model on Test Data - FIXED VERSION
###############################################################################

# First filter data by time window
best_nstates <- 8

test_data_for_hmm <- test_data %>% 
  select(all_of(top_features))

# Verify dimensions match
n_dim <- ncol(test_data_for_hmm)
cat("Number of features for HMM:", n_dim, "\n")
cat("Training features:", paste(names(train_data_for_hmm), collapse=", "), "\n")
cat("Testing features:", paste(names(test_data_for_hmm), collapse=", "), "\n")

# Train the best model
best_model <- depmix(
  lapply(names(train_data_for_hmm), function(v) as.formula(paste(v, "~ 1"))),
  data = train_data,
  nstates = best_nstates,
  family = replicate(n_dim, gaussian(), simplify=FALSE)
)

# Generate random feasible starting values
init_params <- runif(length(getpars(best_model)), 0.01, 0.1)

best_model <- setpars(best_model, init_params)

# Now fit the model
best_fit <- fit(best_model, verbose=FALSE)
print(summary(best_fit))

# Calculate training log-likelihood
train_ll <- logLik(best_fit)
train_norm_ll <- as.numeric(train_ll) / nrow(train_data_for_hmm)
cat("Training normalized log-likelihood:", train_norm_ll, "\n")


# Test model with exact same structure
test_model <- depmix(
  lapply(names(test_data_for_hmm), function(v) as.formula(paste(v, "~ 1"))),
  data = test_data_for_hmm,
  nstates = best_nstates,
  family = replicate(n_dim, gaussian(), simplify=FALSE)
)

# Set parameters from trained model
test_model <- setpars(test_model, getpars(best_fit))


# Get the parameter vector length
param_length <- length(getpars(test_model))

# Create a fixed vector of the correct length
fixed_params <- rep(TRUE, param_length)

# Use forwardbackward algorithm
fb_test <- forwardbackward(test_model)
test_ll_fb <- fb_test$logLike
test_norm_ll_fb <- test_ll_fb / nrow(test_data_for_hmm)

cat("Test normalized log-likelihood (Approach 2):", test_norm_ll_fb, "\n")

# For consistency, use the first approach for subsequent calculations
test_norm_ll <- test_norm_ll_fb

# Calculate difference between training and test log-likelihoods
ll_diff <- abs(train_norm_ll - test_norm_ll)
cat("Difference in normalized log-likelihood:", ll_diff, "\n")


###############################################################################
# 6) Anomaly Detection - Threshold Determination
###############################################################################

# Partition test data into approximately 10 equal subsets (weeks)
# Each subset will represent about 1 week of data
# Make sure we have enough data points per partition
n_partitions <- min(10, floor(nrow(test_data_for_hmm) / 10))
cat("Creating", n_partitions, "partitions from test data\n")

# Create sequential partitions
test_partitions <- test_data_for_hmm
test_partitions$partition <- cut(1:nrow(test_partitions), 
                                 breaks = n_partitions,
                                 labels = FALSE)

# Calculate log-likelihood for each partition
partition_results <- data.frame(
  partition = integer(),
  sample_size = integer(),
  log_likelihood = double(),
  norm_log_likelihood = double(),
  deviation = double()
)

# Function to safely calculate log-likelihood of a partition using forwardbackward
safe_calc_partition_ll <- function(partition_data, model_states) {
  if (nrow(partition_data) < 3) {
    return(NA)  # Not enough data points
  }
  
  # Create model for this partition with EXACTLY the same structure as the original
  tryCatch({
    partition_model <- depmix(
      lapply(names(partition_data), function(v) as.formula(paste(v, "~ 1"))),
      data = partition_data,
      nstates = model_states,
      family = replicate(ncol(partition_data), gaussian(), simplify = FALSE)
    )
    
    # Set parameters from best model - only if parameter counts match
    if(length(getpars(partition_model)) == length(getpars(best_fit))) {
      partition_model <- setpars(partition_model, getpars(best_fit))
      
      # Use forwardbackward algorithm for log-likelihood calculation
      fb_result <- forwardbackward(partition_model)
      return(fb_result$logLike)
    } else {
      cat("Parameter count mismatch - retraining model for partition\n")
      # Alternative: fit a new model from scratch just to get log-likelihood
      partition_fit <- fit(partition_model, verbose = FALSE)
      return(logLik(partition_fit))
    }
  }, error = function(e) {
    cat("Error calculating log-likelihood:", e$message, "\n")
    return(NA)
  })
}

# Process each partition
for (i in 1:n_partitions) {
  # Extract partition
  partition_data <- test_partitions[test_partitions$partition == i, ]
  
  # Skip if empty or too small
  if (nrow(partition_data) < 3) {
    cat("Partition", i, "has insufficient data, skipping\n")
    next
  }
  
  # Keep only the top features for modeling, excluding partition column
  partition_data_for_model <- partition_data[, top_features, drop = FALSE]
  
  # Calculate log-likelihood for this partition
  partition_ll <- safe_calc_partition_ll(partition_data_for_model, best_nstates)
  
  if (!is.na(partition_ll)) {
    partition_norm_ll <- partition_ll / nrow(partition_data)
    
    # Calculate deviation from training log-likelihood
    deviation <- abs(train_norm_ll - partition_norm_ll)
    
    # Add to results
    partition_results <- rbind(
      partition_results,
      data.frame(
        partition = i,
        sample_size = nrow(partition_data),
        log_likelihood = partition_ll,
        norm_log_likelihood = partition_norm_ll,
        deviation = deviation
      )
    )
    
    cat("Partition", i, "has deviation:", deviation, "\n")
  } else {
    cat("Could not calculate log-likelihood for partition", i, "\n")
  }
}

# Check if we have results
if (nrow(partition_results) > 0) {
  # Determine threshold based on maximum deviation in test partitions
  threshold <- max(partition_results$deviation) * 1.1  # Adding 10% margin
  cat("Anomaly detection threshold:", threshold, "\n")
  
  # Visualize partition deviations
  p5 <- ggplot(partition_results, aes(x = factor(partition), y = deviation)) +
    geom_bar(stat = "identity", fill = "skyblue") +
    geom_hline(yintercept = threshold, color = "red", linetype = "dashed") +
    labs(title = "Log-Likelihood Deviation by Test Partition",
         x = "Partition",
         y = "Deviation from Training Log-Likelihood") +
    theme_bw()
  
  print(p5)
} else {
  cat("No valid partition results obtained, cannot determine threshold\n")
  # Set a reasonable default based on training data
  threshold <- 1.0  # This is just a placeholder
  cat("Using default threshold:", threshold, "\n")
}

# Final summary of analysis
cat("\n========= SUMMARY OF HMM ANOMALY DETECTION ANALYSIS =========\n")
cat("Best HMM model had", best_nstates, "states\n")
cat("Features used:", paste(top_features, collapse=", "), "\n")
cat("Training normalized log-likelihood:", train_norm_ll, "\n")
cat("Test normalized log-likelihood:", test_norm_ll, "\n")
cat("Anomaly detection threshold:", threshold, "\n")
if (nrow(partition_results) > 0) {
  cat("Number of test partitions analyzed:", nrow(partition_results), "\n")
  cat("Maximum deviation in normal test data:", max(partition_results$deviation), "\n")
}

