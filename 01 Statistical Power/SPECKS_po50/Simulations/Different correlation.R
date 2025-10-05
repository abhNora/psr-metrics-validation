# Load required libraries
library(caret)
library(doParallel)
library(foreach)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)
library(mvtnorm)

# Global seed for reproducibility
set.seed(123)

# Simulation grid: sample sizes, number of predictors, and shifted mean
sample_sizes <- c(50, 100, 250, 500, 1000) * 2
num_variables <- c(2, 5, 10, 25, 50, 100)
rhos <- c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)
n_reps <- 10000
param_grid <- expand.grid(N = sample_sizes, p = num_variables, rho = rhos)

# Prepare storage for results
results <- vector("list", nrow(param_grid))
names(results) <- paste0("N", param_grid$N, "_p", param_grid$p, "_d", param_grid$rho)

# Set up parallel backend: use all but one core
n_cores <- parallel::detectCores() - 1
cl <- makeCluster(n_cores)
registerDoParallel(cl)

# main loop over scenarios
for (i in seq_len(nrow(param_grid))) {
  N <- param_grid$N[i]
  p <- param_grid$p[i]
  rho <- param_grid$rho[i]
  
  # Construct covariance matrix for Y1 (correlated)
  Sigma <- (1 - rho) * diag(p) + rho
  
  metrics <- foreach(
    rep = seq_len(n_reps),
    .packages = c("caret", "mvtnorm"),
    .combine  = rbind
  ) %dopar% {
    # Unique seed per replicate
    set.seed(10000 * (i - 1) + rep)
    
    # 1) generate original (mean=10, correlated) and synthetic (mean=10, uncorrelated)
    Y1 <- as.data.frame(rmvnorm(n = N/2, mean = rep(10, p), sigma = Sigma))
    Y2 <- as.data.frame(rmvnorm(n = N/2, mean = rep(10, p), sigma = diag(p)))
    names(Y1) <- names(Y2) <- paste0("X", seq_len(p))
    
    # 2) label and pool
    df <- rbind(
      transform(Y1, label = 0),   
      transform(Y2, label = 1)    
    )
    df$label <- as.factor(df$label)
    
    # Split train/test (50/50)
    idx       <- createDataPartition(y = seq_len(N), p = 0.5, list = FALSE)
    df_train <- df[idx, ]
    df_test <- df[-idx, ]
    
    # Fit logistic model on train, predict on test
    logit_model      <- glm(as.factor(label) ~ ., data = df_train, family = binomial)
    df_test$propensity    <- predict(logit_model, newdata = df_test, type = "response")
    
    # Compute counts & proportion
    n1_test <- nrow(df_test[df_test$label==0, ])
    n2_test <- nrow(df_test[df_test$label==1, ])
    c_test <- n2_test / (n1_test + n2_test)
    N_test <- n1_test + n2_test
    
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
    
    c(n1 = n1_test, n2 = n2_test, N = N_test, c = c_test, specks = specks, po50 = po50)
  }
  
  # store results
  results[[i]] <- list(
    N      = N,
    p      = p,
    rho    = rho,
    n1_metrics     = metrics[ , "n1"  ], 
    n2_metrics     = metrics[ , "n2"  ],
    N_metrics      = metrics[ , "N"  ],
    c_metrics      = metrics[ , "c"  ],
    specks = metrics[ , "specks"],
    po50   = metrics[ , "po50"  ]
  )
  
  # Print progress
  cat(sprintf(
    "Finished scenario %d/%d: N=%d, p=%d, rho=%.2f \n",
    i, nrow(param_grid), N, p, rho
  ))
  
}

# Save workspace
save.image(file = "03 Workspace/StatPowerCorrelation-SPECKSpo50.RData")
