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
sample_sizes <- c(50, 100, 250, 500, 1000)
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
    
    # Random 50/50 original vs. synthetic labels
    idx       <- sample(seq_len(nrow(df)), size = floor(nrow(df) / 2), replace = FALSE)
    df$label  <- as.factor(ifelse(seq_len(N) %in% idx, 0, 1))
    
    # Fit logistic on full data, predict on same data
    logit_model      <- glm(as.factor(label) ~ ., data = df, family = binomial)
    df$propensity    <- predict(logit_model, type = "response")
    
    # Compute counts & proportion
    n1 <- nrow(df[df$label==0, ])
    n2 <- nrow(df[df$label==1, ])
    c <- n2 / (n1 + n2)
    N <- n1 + n2
    
    # ---- pMSE ----
    pMSE <- (1 / N) * sum((df$propensity - c)^2)
    
    # ---- SPECKS ----
    # Compute ECDFs
    ecdf_train <- ecdf(df$propensity[df$label == 0])
    ecdf_test <- ecdf(df$propensity[df$label == 1])
    
    # Compute SPECKS (Kolmogorov-Smirnov Statistic)
    all_scores <- sort(unique(df$propensity))
    specks <- max(abs(ecdf_train(all_scores) - ecdf_test(all_scores)))
    
    # ---- PO50 ----
    # Classify records based on 50% threshold
    df$predicted_label <- ifelse(df$propensity >= c, 1, 0)
    
    # Count correctly classified records
    correct_classifications <- sum(df$predicted_label == df$label)
    
    # Compute PO50
    po50 <- (((correct_classifications / nrow(df)) * 100) - 50)
    
    # return a row of metrics
    c(n1 = n1, n2 = n2, N = N, c = c, pMSE = pMSE, specks = specks, po50 = po50)
  }
  
  # Store results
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
save.image(file = "03 Workspace/SynthpopMethodology.RData")
