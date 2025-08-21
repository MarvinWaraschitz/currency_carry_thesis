source("Code_2.R")
library(dplyr)
library(tidyr)
library(moments)
library(zoo)

###############################
###############################
###########Forward1M###########
###############################
###############################

# List of currencies
currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP")

all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry1M, Return1M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry1M"), paste0(curr, "_Return1M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
portfolio_data_DM_1M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry1M"))
carry_matrix_DM_1M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_DM_1M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return1M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_DM_1M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]
# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 12, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1:11), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 12
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(12)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 12
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(12)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 12
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(12)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_DM_1M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_DM_1M)

##################
##################
#Emerging markets#
##################
##################

# List of currencies
currencies <- c("CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN", "RUB")

all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry1M, Return1M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry1M"), paste0(curr, "_Return1M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
portfolio_data_EM_1M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry1M"))
carry_matrix_EM_1M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_EM_1M <- weight_matrix

return_matrix <- portfolio_data %>% select(ends_with("_Return1M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_EM_1M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]
# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 12, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1:11), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 12
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(12)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 12
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(12)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 12
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(12)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_EM_1M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_EM_1M)

###############
#Both together#
###############

# List of currencies
currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP","CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN","RUB")

all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry1M, Return1M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry1M"), paste0(curr, "_Return1M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
portfolio_data_DMEM_1M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry1M"))
carry_matrix_DMEM_1M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_DMEM_1M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return1M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_DMEM_1M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]
# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 12, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1:11), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 12
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(12)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 12
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(12)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 12
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(12)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_DMEM_1M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_DMEM_1M)


###############################
###############################
###########Forward3M###########
###############################
###############################

# List of currencies
currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP")

# gather relevant data
all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry3M, Return3M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry3M"), paste0(curr, "_Return3M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
# Keep only every 3rd month for rebalancing
portfolio_data <- portfolio_data %>%
  arrange(Date) %>%
  filter(row_number() %% 3 == 1)  # Keeps every 3rd row
portfolio_data_DM_3M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry3M"))
carry_matrix_DM_3M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_DM_3M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return3M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_DM_3M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]

# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 4, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1:3), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 4
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(4)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 4
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(4)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 4
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(4)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_DM_3M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_DM_3M)

##################
##################
#Emerging markets#
##################
##################

# List of currencies
currencies <- c("CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN","RUB")

# gather relevant data
all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry3M, Return3M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry3M"), paste0(curr, "_Return3M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
# Keep only every 3rd month for rebalancing
portfolio_data <- portfolio_data %>%
  arrange(Date) %>%
  filter(row_number() %% 3 == 1)  # Keeps every 3rd row
portfolio_data_EM_3M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry3M"))
carry_matrix_EM_3M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_EM_3M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return3M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_EM_3M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]

# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 4, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1:3), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 4
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(4)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 4
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(4)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 4
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(4)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_EM_3M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_EM_3M)


###############
#Both together#
###############

# List of currencies
currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP","CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN","RUB")

# gather relevant data
all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry3M, Return3M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry3M"), paste0(curr, "_Return3M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
# Keep only every 3rd month for rebalancing
portfolio_data <- portfolio_data %>%
  arrange(Date) %>%
  filter(row_number() %% 3 == 1)  # Keeps every 3rd row
portfolio_data_DMEM_3M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry3M"))
carry_matrix_DMEM_3M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_DMEM_3M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return3M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_DMEM_3M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]

# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 4, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1:3), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 4
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(4)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 4
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(4)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 4
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(4)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_DMEM_3M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_DMEM_3M)

##############################
##############################
##########Forward6M###########
##############################
##############################

# List of currencies
currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP")

all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry6M, Return6M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry6M"), paste0(curr, "_Return6M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
portfolio_data <- portfolio_data %>%
  arrange(Date) %>%
  filter(row_number() %% 6 == 1)  # Keeps every 6th row
portfolio_data_DM_6M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry6M"))
carry_matrix_DM_6M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_DM_6M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return6M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_DM_6M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]

# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 2, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 2
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(2)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 2
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(2)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 2
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(2)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_DM_6M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_DM_6M)

##################
##################
#Emerging markets#
##################
##################

# List of currencies
currencies <- c("CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN", "RUB")

all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry6M, Return6M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry6M"), paste0(curr, "_Return6M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
portfolio_data <- portfolio_data %>%
  arrange(Date) %>%
  filter(row_number() %% 6 == 1)  # Keeps every 6th row
portfolio_data_EM_6M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry6M"))
carry_matrix_EM_6M <- carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_EM_6M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return6M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_EM_6M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]

# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 2, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 2
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(2)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 2
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(2)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 2
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(2)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_EM_6M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_EM_6M)

###############
#Both together#
###############

# List of currencies
currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP","CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN","RUB")

all_data <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry6M, Return6M_) %>% arrange(Date)
  colnames(data) <- c("Date", paste0(curr, "_Carry6M"), paste0(curr, "_Return6M_"))
  return(data)
})
portfolio_data <- Reduce(function(x, y) full_join(x, y, by = "Date"), all_data) %>% arrange(Date)
portfolio_data <- portfolio_data %>%
  arrange(Date) %>%
  filter(row_number() %% 6 == 1)  # Keeps every 6th row
portfolio_data_DMEM_6M <- portfolio_data
carry_matrix <- portfolio_data %>% select(ends_with("_Carry6M"))
carry_matrix_DMEM_6M <-carry_matrix
# calculate the rank
rank_matrix <- t(apply(carry_matrix, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df <- as.data.frame(rank_matrix)
colnames(rank_df) <- currencies
N_t <- rowSums(!is.na(carry_matrix))

# calculate z_t to ensure weights sum to 1 (long) and -1 (short)
adjusted_rank_matrix <- sweep(rank_matrix, 1, (N_t + 1) / 2, FUN = "-")
z_t <- 2 / rowSums(abs(adjusted_rank_matrix), na.rm = TRUE)
weight_matrix <- sweep(adjusted_rank_matrix, 1, z_t, FUN = "*")
weight_matrix_DMEM_6M <- weight_matrix
return_matrix <- portfolio_data %>% select(ends_with("_Return6M_"))
portfolio_returns <- rowSums(weight_matrix * return_matrix, na.rm = TRUE)
portfolio_results <- data.frame(Date = portfolio_data$Date, Portfolio_Return = portfolio_returns)
portfolio_results <- portfolio_results[-nrow(portfolio_results), ]
portfolio_results_DMEM_6M <- portfolio_results
# equally weighted portfolio
equal_weight_matrix <- carry_matrix  
equal_weight_matrix <- ifelse(!is.na(carry_matrix), 1 / N_t, NA)
equal_weighted_returns <- rowSums(equal_weight_matrix * return_matrix, na.rm = TRUE)
equal_weighted_results <- data.frame(Date = portfolio_data$Date, Equal_Weighted_Return = equal_weighted_returns)
equal_weighted_results <- equal_weighted_results[-nrow(equal_weighted_results), ]

# 12 month moving average
carry_matrix_ma <- carry_matrix %>%
  mutate(across(everything(), ~ rollapply(.x, width = 2, FUN = mean, align = "right", fill = NA, na.rm = TRUE)))

rank_matrix_ma <- t(apply(carry_matrix_ma, 1, function(row) rank(row, ties.method = "average", na.last = "keep")))
rank_df_ma <- as.data.frame(rank_matrix_ma)
colnames(rank_df_ma) <- currencies
N_t_ma <- rowSums(!is.na(carry_matrix_ma))
adjusted_rank_matrix_ma <- sweep(rank_matrix_ma, 1, (N_t_ma + 1) / 2, FUN = "-")
z_t_ma <- 2 / rowSums(abs(adjusted_rank_matrix_ma), na.rm = TRUE)
weight_matrix_ma <- sweep(adjusted_rank_matrix_ma, 1, z_t_ma, FUN = "*")

# Compute portfolio returns using the new carry1–12 ranking
portfolio_returns_ma <- rowSums(weight_matrix_ma * return_matrix, na.rm = TRUE)
portfolio_results_ma <- data.frame(Date = portfolio_data$Date, Carry1_12_Portfolio_Return = portfolio_returns_ma)
portfolio_results_ma <- portfolio_results_ma[-(1), ]
portfolio_results_ma <- portfolio_results_ma[-nrow(portfolio_results_ma), ]

# Calculate portfolio statistics for Carry1M
mean_return_ls <- mean(portfolio_results$Portfolio_Return, na.rm = TRUE) * 2
sd_return_ls <- sd(portfolio_results$Portfolio_Return, na.rm = TRUE) * sqrt(2)
skewness_return_ls <- skewness(portfolio_results$Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls <- kurtosis(portfolio_results$Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls <- mean_return_ls / sd_return_ls

# Calculate portfolio statistics for equally weighted portfolio
mean_return_eq <- mean(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * 2
sd_return_eq <- sd(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE) * sqrt(2)
skewness_return_eq <- skewness(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
kurtosis_return_eq <- kurtosis(equal_weighted_results$Equal_Weighted_Return, na.rm = TRUE)
sharpe_ratio_eq <- mean_return_eq / sd_return_eq

# Calculate portfolio statistics for Carry1-12
mean_return_ls12 <- mean(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * 2
sd_return_ls12 <- sd(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE) * sqrt(2)
skewness_return_ls12 <- skewness(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
kurtosis_return_ls12 <- kurtosis(portfolio_results_ma$Carry1_12_Portfolio_Return, na.rm = TRUE)
sharpe_ratio_ls12 <- mean_return_ls12 / sd_return_ls12

# Create summary table
portfolio_summary_DMEM_6M <- data.frame(
  Portfolio = c("Carry1M", "Equal-Weighted", "Carry1-12"),
  Mean_Return = round(c(mean_return_ls, mean_return_eq, mean_return_ls12), 2),
  Return_SD = round(c(sd_return_ls, sd_return_eq,sd_return_ls12), 2),
  Skewness = round(c(skewness_return_ls, skewness_return_eq,skewness_return_ls12), 2),
  Kurtosis = round(c(kurtosis_return_ls, kurtosis_return_eq,kurtosis_return_ls12), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_ls, sharpe_ratio_eq,sharpe_ratio_ls12), 2)
)

print(portfolio_summary_DMEM_6M)