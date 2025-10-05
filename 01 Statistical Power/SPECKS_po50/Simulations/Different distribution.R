# Load required libraries
library(caret)
library(doParallel)
library(foreach)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)
library(fGarch)

# Global seed for reproducibility
set.seed(123)

# Simulation grid: sample sizes, number of predictors, and shifted mean
sample_sizes <- c(50, 100, 250, 500, 1000) * 2
num_variables <- c(2, 5, 10, 25, 50, 100)
xis  <- c(10, 20, 30, 40, 50, 60, 70, 80, 90)
n_reps <- 10000
param_grid <- expand.grid(N = sample_sizes, p = num_variables, xi = xis)

# Prepare storage for results
results <- vector("list", nrow(param_grid))
names(results) <- paste0("N", param_grid$N, "_p", param_grid$p, "_x", param_grid$xi)

# Set up parallel backend: use all but one core
n_cores <- parallel::detectCores() - 1
cl <- makeCluster(n_cores)
registerDoParallel(cl)

# main loop over scenarios
for (i in seq_len(nrow(param_grid))) {
  N <- param_grid$N[i]
  p <- param_grid$p[i]
  xi <- param_grid$xi[i]
  
  metrics <- foreach(
    rep = seq_len(n_reps),
    .packages = c("caret", "fGarch"),
    .combine  = rbind
  ) %dopar% {
    # Unique seed per replicate
    set.seed(10000 * (i - 1) + rep)
    
    # 1) Generate original sample (Y1) from a **skew normal** distribution
    #    with mean = 10, sd = 1, and skewness xi (xi > 1: positive skew, xi < 1: negative skew).
    #    Generate synthetic sample (Y2) from a standard normal distribution (mean = 10, sd = 1).
    #    Both Y1 and Y2 have p predictors and (n/2) rows.
    Y1 <- as.data.frame(matrix(rsnorm((N/2) * p, mean = 10, sd = 1, xi = xi), nrow = (N/2), ncol = p))
    Y2 <- as.data.frame(matrix(rnorm((N/2) * p, mean = 10, sd = 1), nrow = (N/2), ncol = p))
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
    xi     = xi,
    n1_metrics     = metrics[ , "n1"  ], 
    n2_metrics     = metrics[ , "n2"  ],
    N_metrics      = metrics[ , "N"  ],
    c_metrics      = metrics[ , "c"  ],
    specks = metrics[ , "specks"],
    po50   = metrics[ , "po50"  ]
  )
  
  # Print progress
  cat(sprintf(
    "Finished scenario %d/%d: N=%d, p=%d, xi=%g \n",
    i, nrow(param_grid), N, p, xi
  ))
  
}

# Save workspace
save.image(file = "03 Workspace/StatPowerDistribution-SPECKSpo50.RData")
