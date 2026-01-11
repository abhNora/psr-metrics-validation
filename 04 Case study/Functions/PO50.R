PO50 <- function(OD, SD, split = 0.5, alpha = 0.05){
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
  
  # ---- PO50 ----
  # Classify records based on 50% threshold
  df_test$predicted_label <- ifelse(df_test$propensity >= c_test, 1, 0)
  
  # Count correctly classified records
  correct_classifications <- sum(df_test$predicted_label == df_test$label)
  
  # Compute PO50
  po50 <- (((correct_classifications / nrow(df_test)) * 100) - 50)
  
  # thresholds for PO50 (Binomial on percent scale)
  p0       <- c_test^2 + (1 - c_test)^2 # P(correct by chance)
  lower_k  <- stats::qbinom(alpha/2, N_test, p0)
  upper_k  <- stats::qbinom(1 - alpha/2, N_test, p0)
  lower_po <- (100 * lower_k / N_test) - 50
  upper_po <- (100 * upper_k / N_test) - 50
  
  # Accept H_0:
  decision <- ifelse(po50 < lower_po | po50 > upper_po, FALSE, TRUE)
  
  # p-value
  p_lower <- stats::pbinom(correct_classifications, size = N_test, prob = p0)          
  p_upper <- stats::pbinom(correct_classifications - 1, size = N_test, prob = p0, 
                           lower.tail = FALSE)   
  p_value <- 2 * min(p_lower, p_upper)
  p_value <- min(p_value, 1)
  
  return(c(po50 = po50, threshold_lower = lower_po, threshold_upper = upper_po, 
           H0_accepted = as.numeric(decision), p_value = p_value))
}
