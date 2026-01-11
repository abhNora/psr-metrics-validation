pMSE <- function(OD, SD, alpha = 0.05){
  # Combine OD SD and add df$label where 0=OD, 1=SD
  q <- ncol(OD)
  OD$label <- 0
  SD$label <- 1
  df <- rbind(OD, SD)
  
  # Fit logistic on full data, predict on same data
  logit_model      <- glm(as.factor(label) ~ ., data = df, family = binomial)
  df$propensity    <- predict(logit_model, newdata = df, type = "response")
  
  # Compute counts & proportion
  n1 <- nrow(df[df$label==0, ])
  n2 <- nrow(df[df$label==1, ])
  c <- n2 / (n1 + n2)
  N <- n1 + n2
  
  # ---- pMSE ----
  pMSE <- (1 / N) * sum((df$propensity - c)^2)
  
  # thresholds for pMSE (scaled chi-square)
  scale_fac <- ((1 - c) * c) / N
  upper_p   <- stats::qchisq(1 - alpha, df = q) * scale_fac
  
  # Accept H_0:
  decision <- ifelse(pMSE > upper_p, FALSE, TRUE)
  
  # p-value
  statistic <- pMSE / scale_fac
  p_value <- pchisq(statistic, df = q, lower.tail=FALSE)
  
  return(c(pMSE = pMSE, threshold = upper_p, 
           H0_accepted = as.numeric(decision), p_value = p_value))
}
