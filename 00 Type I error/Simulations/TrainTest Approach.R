# Load required libraries
library(caret)
library(doParallel)
library(foreach)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)

# Global seed for reproducibility
set.seed(123)

# Simulation grid: sample sizes and number of predictors
sample_sizes <- c(50, 100, 250, 500, 1000) * 2
num_variables <- c(2, 5, 10, 25, 50, 100)
n_reps <- 10000
param_grid <- expand.grid(N = sample_sizes, p = num_variables)

# Prepare storage for results
results <- vector("list", nrow(param_grid))
names(results) <- paste0("N", param_grid$N, "_p", param_grid$p)

# Set up parallel backend: use all but one core
n_cores <- parallel::detectCores() - 1  
cl <- makeCluster(n_cores)
registerDoParallel(cl)

for (i in seq_len(nrow(param_grid))) {
  N <- param_grid$N[i]
  p <- param_grid$p[i]
  
  metrics <- foreach(
    rep = seq_len(n_reps),
    .packages = "caret",
    .combine  = rbind
  ) %dopar% {
    # Unique seed per replicate
    set.seed(10000 * (i - 1) + rep)
    
    # Simulate predictors
    df <- as.data.frame(matrix(rnorm(N * p), nrow = N, ncol = p))
    names(df) <- paste0("X", seq_len(p))
    
    # Split train/test (50/50)
    idx       <- createDataPartition(y = seq_len(N), p = 0.5, list = FALSE)
    df_train <- df[idx, ]
    df_test <- df[-idx, ]
    
    # Sample 50/50 label assignment
    idx_train <- sample(seq_len(nrow(df_train)), size = floor(nrow(df_train) / 2), replace = FALSE)
    idx_test <- sample(seq_len(nrow(df_test)), size = floor(nrow(df_test) / 2), replace = FALSE)
    df_train$label  <- as.factor(ifelse(seq_len(nrow(df_train)) %in% idx_train, 0, 1))
    df_test$label  <- as.factor(ifelse(seq_len(nrow(df_test)) %in% idx_test, 0, 1))
    
    #Fit logistic model on train, predict on test
    logit_model      <- glm(as.factor(label) ~ ., data = df_train, family = binomial)
    df_test$propensity    <- predict(logit_model, newdata = df_test, type = "response")
    
    # Compute counts & proportion
    n1_test <- nrow(df_test[df_test$label==0, ])
    n2_test <- nrow(df_test[df_test$label==1, ])
    c_test <- n2_test / (n1_test + n2_test)
    N_test <- n1_test + n2_test
    
    # ---- pMSE ----
    pMSE <- (1 / N_test) * sum((df_test$propensity - c_test)^2)
    
    # ---- SPECKS ----
    # Compute ECDFs
    ecdf_train <- ecdf(df_test$propensity[df_test$label == 0])
    ecdf_test <- ecdf(df_test$propensity[df_test$label == 1])
    
    # Compute SPECKS (Kolmogorov-Smirnov Statistic)
    all_scores <- sort(unique(df_test$propensity))
    specks <- max(abs(ecdf_train(all_scores) - ecdf_test(all_scores)))
    
    # ---- PO50 ----
    # Classify records based on 50% threshold
    df_test$predicted_label <- ifelse(df_test$propensity >= c_test, 1, 0)
    
    # Count correctly classified records
    correct_classifications <- sum(df_test$predicted_label == df_test$label)
    
    # Compute PO50
    po50 <- (((correct_classifications / nrow(df_test)) * 100) - 50)
    
    c(n1 = n1_test, n2 = n2_test, N = N_test, c = c_test, pMSE = pMSE, specks = specks, po50 = po50)
  }
  
  # store results
  results[[i]] <- list(
    N      = N,
    p      = p,
    n1_metrics     = metrics[ , "n1"  ], 
    n2_metrics     = metrics[ , "n2"  ],
    N_metrics      = metrics[ , "N"  ],
    c_metrics      = metrics[ , "c"  ],
    pMSE   = metrics[ , "pMSE"  ],
    specks = metrics[ , "specks"],
    po50   = metrics[ , "po50"  ]
  )
  
  # Print progress
  cat(sprintf(
    "Done %3d/%d: N=%5d, p=%3d \n",
    i, nrow(param_grid),
    N, p
  ))
  
}

# Save workspace
save.image(file = "03 Workspace/TrainTestApproach.RData")

