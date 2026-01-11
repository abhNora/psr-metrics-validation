SPECKS <- function(OD, SD, split = 0.5, alpha = 0.05){
  # Combine OD SD and add df$label where 0=OD, 1=SD
  q <- ncol(OD)
  OD$label <- 0
  SD$label <- 1
  df <- rbind(OD, SD)
  
  # Split train/test (50/50)
  idx <- caret::createDataPartition(y = seq_len(nrow(df)), p = split, list = FALSE)
  df_train <- df[idx, ]
  df_test <- df[-idx, ]
  
  # Fit logistic on full data, predict on same data
  logit_model <- glm(as.factor(label) ~ ., data = df_train, family = binomial)
  df_test$propensity <- predict(logit_model, newdata = df_test, type = "response")
  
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
  
  # threshold for SPECKS (asymptotic KS)
  Neff    <- n1_test * n2_test / (n1_test + n2_test)
  k_alpha <- sqrt(-0.5 * log(alpha/2))
  crit_ks <- k_alpha / sqrt(Neff)
  
  # Accept H_0:
  decision <- ifelse(specks > crit_ks, FALSE, TRUE)
  
  # p-value
  p_value <- stats::ks.test(
    df_test$propensity[df_test$label == 0],
    df_test$propensity[df_test$label == 1],
    exact = FALSE
  )$p.value
  
  return(c(specks = specks, threshold = crit_ks, 
           H0_accepted = as.numeric(decision), p_value = p_value))
}
