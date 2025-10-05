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
sample_sizes <- c(50, 100, 250, 500, 1000) 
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
    
    # Fit logistic model on train, predict on test
    logit_model      <- glm(as.factor(label) ~ ., data = df, family = binomial)
    df$propensity    <- predict(logit_model, type = "response")
    
    # Compute counts & proportion
    n1 <- nrow(df[df$label==0, ])
    n2 <- nrow(df[df$label==1, ])
    c <- n2 / (n1 + n2)
    N <- n1 + n2
    
    # ---- pMSE ----
    pMSE <- (1 / N) * sum((df$propensity - c)^2)
    
    c(n1 = n1, n2 = n2, N = N, c = c, pMSE = pMSE)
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
    pMSE = metrics[ , "pMSE"]
  )
  
  # Print progress
  cat(sprintf(
    "Finished scenario %d/%d: N=%d, p=%d, xi=%g \n",
    i, nrow(param_grid), N, p, xi
  ))
  
}

# Save workspace
save.image(file = "03 Workspace/StatPowerDistribution-pMSE.RData")
