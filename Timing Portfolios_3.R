source("Portfolios_3.R")
library(moments)

###############################
###############################
###########Forward1M###########
###############################
###############################
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_DM_1M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_DM_1M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_DM_1M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_DM_1M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_DM_1M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_DM_1M <- portfolio_data_DM_1M %>% select(ends_with("_Return1M_"))
portfolio_returns_zero_DM_1M <- rowSums(weight_matrix_zero_DM_1M * return_matrix_DM_1M, na.rm = TRUE)
portfolio_returns_zero_DM_1M <-portfolio_returns_zero_DM_1M[-length(portfolio_returns_zero_DM_1M)]
portfolio_returns_avg_DM_1M <- rowSums(weight_matrix_avg_DM_1M * return_matrix_DM_1M, na.rm = TRUE)
portfolio_returns_avg_DM_1M <- portfolio_returns_avg_DM_1M[-length(portfolio_returns_avg_DM_1M)]

mean_return_zero <- mean(portfolio_returns_zero_DM_1M, na.rm = TRUE)*12
sd_return_zero <- sd(portfolio_returns_zero_DM_1M, na.rm = TRUE)*sqrt(12)
skewness_return_zero <- skewness(portfolio_returns_zero_DM_1M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_DM_1M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_DM_1M, na.rm = TRUE)*12
sd_return_avg <- sd(portfolio_returns_avg_DM_1M, na.rm = TRUE)*sqrt(12)
skewness_return_avg <- skewness(portfolio_returns_avg_DM_1M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_DM_1M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_DM_1M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_DM_1M)

##################
##################
#Emerging markets#
##################
##################
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_EM_1M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_EM_1M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_EM_1M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_EM_1M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_EM_1M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_EM_1M <- portfolio_data_EM_1M %>% select(ends_with("_Return1M_"))
portfolio_returns_zero_EM_1M <- rowSums(weight_matrix_zero_EM_1M * return_matrix_EM_1M, na.rm = TRUE)
portfolio_returns_zero_EM_1M <-portfolio_returns_zero_EM_1M[-length(portfolio_returns_zero_EM_1M)]
portfolio_returns_avg_EM_1M <- rowSums(weight_matrix_avg_EM_1M * return_matrix_EM_1M, na.rm = TRUE)
portfolio_returns_avg_EM_1M <- portfolio_returns_avg_EM_1M[-length(portfolio_returns_avg_EM_1M)]

mean_return_zero <- mean(portfolio_returns_zero_EM_1M, na.rm = TRUE)*12
sd_return_zero <- sd(portfolio_returns_zero_EM_1M, na.rm = TRUE)*sqrt(12)
skewness_return_zero <- skewness(portfolio_returns_zero_EM_1M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_EM_1M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_EM_1M, na.rm = TRUE)*12
sd_return_avg <- sd(portfolio_returns_avg_EM_1M, na.rm = TRUE)*sqrt(12)
skewness_return_avg <- skewness(portfolio_returns_avg_EM_1M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_EM_1M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_EM_1M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_EM_1M)

###############
#Both together#
###############
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_DMEM_1M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_DMEM_1M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_DMEM_1M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_DMEM_1M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_DMEM_1M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_DMEM_1M <- portfolio_data_DMEM_1M %>% select(ends_with("_Return1M_"))
portfolio_returns_zero_DMEM_1M <- rowSums(weight_matrix_zero_DMEM_1M * return_matrix_DMEM_1M, na.rm = TRUE)
portfolio_returns_zero_DMEM_1M <-portfolio_returns_zero_DMEM_1M[-length(portfolio_returns_zero_DMEM_1M)]
portfolio_returns_avg_DMEM_1M <- rowSums(weight_matrix_avg_DMEM_1M * return_matrix_DMEM_1M, na.rm = TRUE)
portfolio_returns_avg_DMEM_1M <- portfolio_returns_avg_DMEM_1M[-length(portfolio_returns_avg_DMEM_1M)]

mean_return_zero <- mean(portfolio_returns_zero_DMEM_1M, na.rm = TRUE)*12
sd_return_zero <- sd(portfolio_returns_zero_DMEM_1M, na.rm = TRUE)*sqrt(12)
skewness_return_zero <- skewness(portfolio_returns_zero_DMEM_1M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_DMEM_1M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_DMEM_1M, na.rm = TRUE)*12
sd_return_avg <- sd(portfolio_returns_avg_DMEM_1M, na.rm = TRUE)*sqrt(12)
skewness_return_avg <- skewness(portfolio_returns_avg_DMEM_1M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_DMEM_1M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_DMEM_1M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_DMEM_1M)


###############################
###############################
###########Forward3M###########
###############################
###############################
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_DM_3M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_DM_3M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_DM_3M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_DM_3M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_DM_3M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_DM_3M <- portfolio_data_DM_3M %>% select(ends_with("_Return3M_"))
portfolio_returns_zero_DM_3M <- rowSums(weight_matrix_zero_DM_3M * return_matrix_DM_3M, na.rm = TRUE)
portfolio_returns_zero_DM_3M <-portfolio_returns_zero_DM_3M[-length(portfolio_returns_zero_DM_3M)]
portfolio_returns_avg_DM_3M <- rowSums(weight_matrix_avg_DM_3M * return_matrix_DM_3M, na.rm = TRUE)
portfolio_returns_avg_DM_3M <- portfolio_returns_avg_DM_3M[-length(portfolio_returns_avg_DM_3M)]

mean_return_zero <- mean(portfolio_returns_zero_DM_3M, na.rm = TRUE)*4
sd_return_zero <- sd(portfolio_returns_zero_DM_3M, na.rm = TRUE)*sqrt(4)
skewness_return_zero <- skewness(portfolio_returns_zero_DM_3M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_DM_3M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_DM_3M, na.rm = TRUE)*4
sd_return_avg <- sd(portfolio_returns_avg_DM_3M, na.rm = TRUE)*sqrt(4)
skewness_return_avg <- skewness(portfolio_returns_avg_DM_3M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_DM_3M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_DM_3M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_DM_3M)

##################
##################
#Emerging markets#
##################
##################
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_EM_3M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_EM_3M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_EM_3M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_EM_3M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_EM_3M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_EM_3M <- portfolio_data_EM_3M %>% select(ends_with("_Return3M_"))
portfolio_returns_zero_EM_3M <- rowSums(weight_matrix_zero_EM_3M * return_matrix_EM_3M, na.rm = TRUE)
portfolio_returns_zero_EM_3M <-portfolio_returns_zero_EM_3M[-length(portfolio_returns_zero_EM_3M)]
portfolio_returns_avg_EM_3M <- rowSums(weight_matrix_avg_EM_3M * return_matrix_EM_3M, na.rm = TRUE)
portfolio_returns_avg_EM_3M <- portfolio_returns_avg_EM_3M[-length(portfolio_returns_avg_EM_3M)]

mean_return_zero <- mean(portfolio_returns_zero_EM_3M, na.rm = TRUE)*4
sd_return_zero <- sd(portfolio_returns_zero_EM_3M, na.rm = TRUE)*sqrt(4)
skewness_return_zero <- skewness(portfolio_returns_zero_EM_3M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_EM_3M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_EM_3M, na.rm = TRUE)*4
sd_return_avg <- sd(portfolio_returns_avg_EM_3M, na.rm = TRUE)*sqrt(4)
skewness_return_avg <- skewness(portfolio_returns_avg_EM_3M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_EM_3M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_EM_3M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_EM_3M)

###############
#Both together#
###############
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_DMEM_3M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_DMEM_3M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_DMEM_3M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_DMEM_3M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_DMEM_3M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_DMEM_3M <- portfolio_data_DMEM_3M %>% select(ends_with("_Return3M_"))
portfolio_returns_zero_DMEM_3M <- rowSums(weight_matrix_zero_DMEM_3M * return_matrix_DMEM_3M, na.rm = TRUE)
portfolio_returns_zero_DMEM_3M <-portfolio_returns_zero_DMEM_3M[-length(portfolio_returns_zero_DMEM_3M)]
portfolio_returns_avg_DMEM_3M <- rowSums(weight_matrix_avg_DMEM_3M * return_matrix_DMEM_3M, na.rm = TRUE)
portfolio_returns_avg_DMEM_3M <- portfolio_returns_avg_DMEM_3M[-length(portfolio_returns_avg_DMEM_3M)]

mean_return_zero <- mean(portfolio_returns_zero_DMEM_3M, na.rm = TRUE)*4
sd_return_zero <- sd(portfolio_returns_zero_DMEM_3M, na.rm = TRUE)*sqrt(4)
skewness_return_zero <- skewness(portfolio_returns_zero_DMEM_3M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_DMEM_3M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_DMEM_3M, na.rm = TRUE)*4
sd_return_avg <- sd(portfolio_returns_avg_DMEM_3M, na.rm = TRUE)*sqrt(4)
skewness_return_avg <- skewness(portfolio_returns_avg_DMEM_3M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_DMEM_3M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_DMEM_3M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)
print(portfolio_summary_DMEM_3M)

##############################
##############################
##########Forward6M###########
##############################
##############################

C_bar_zero <- 0  
C_bar_avg <- carry_matrix_DM_6M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_DM_6M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_DM_6M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_DM_6M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_DM_6M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_DM_6M <- portfolio_data_DM_6M %>% select(ends_with("_Return6M_"))
portfolio_returns_zero_DM_6M <- rowSums(weight_matrix_zero_DM_6M * return_matrix_DM_6M, na.rm = TRUE)
portfolio_returns_zero_DM_6M <-portfolio_returns_zero_DM_6M[-length(portfolio_returns_zero_DM_6M)]
portfolio_returns_avg_DM_6M <- rowSums(weight_matrix_avg_DM_6M * return_matrix_DM_6M, na.rm = TRUE)
portfolio_returns_avg_DM_6M <- portfolio_returns_avg_DM_6M[-length(portfolio_returns_avg_DM_6M)]

mean_return_zero <- mean(portfolio_returns_zero_DM_6M, na.rm = TRUE)*2
sd_return_zero <- sd(portfolio_returns_zero_DM_6M, na.rm = TRUE)*sqrt(2)
skewness_return_zero <- skewness(portfolio_returns_zero_DM_6M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_DM_6M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_DM_6M, na.rm = TRUE)*2
sd_return_avg <- sd(portfolio_returns_avg_DM_6M, na.rm = TRUE)*sqrt(2)
skewness_return_avg <- skewness(portfolio_returns_avg_DM_6M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_DM_6M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_DM_6M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_DM_6M)

##################
##################
#Emerging markets#
##################
##################
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_EM_6M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_EM_6M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_EM_6M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_EM_6M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_EM_6M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_EM_6M <- portfolio_data_EM_6M %>% select(ends_with("_Return6M_"))
portfolio_returns_zero_EM_6M <- rowSums(weight_matrix_zero_EM_6M * return_matrix_EM_6M, na.rm = TRUE)
portfolio_returns_zero_EM_6M <-portfolio_returns_zero_EM_6M[-length(portfolio_returns_zero_EM_6M)]
portfolio_returns_avg_EM_6M <- rowSums(weight_matrix_avg_EM_6M * return_matrix_EM_6M, na.rm = TRUE)
portfolio_returns_avg_EM_6M <- portfolio_returns_avg_EM_6M[-length(portfolio_returns_avg_EM_6M)]

mean_return_zero <- mean(portfolio_returns_zero_EM_6M, na.rm = TRUE)*2
sd_return_zero <- sd(portfolio_returns_zero_EM_6M, na.rm = TRUE)*sqrt(2)
skewness_return_zero <- skewness(portfolio_returns_zero_EM_6M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_EM_6M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_EM_6M, na.rm = TRUE)*2
sd_return_avg <- sd(portfolio_returns_avg_EM_6M, na.rm = TRUE)*sqrt(2)
skewness_return_avg <- skewness(portfolio_returns_avg_EM_6M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_EM_6M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_EM_6M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_EM_6M)

###############
#Both together#
###############
C_bar_zero <- 0  
C_bar_avg <- carry_matrix_DMEM_6M %>%
  mutate(across(everything(), ~ cumsum(replace_na(.x, 0)) / cumsum(!is.na(.x))))

indicator_zero <- ifelse(carry_matrix_DMEM_6M > C_bar_zero, 1, -1)
indicator_avg <- carry_matrix_DMEM_6M %>%
  mutate(across(everything(), ~ ifelse(.x > C_bar_avg[[cur_column()]], 1, -1)))

z_t_zero <- 2 / rowSums(abs(indicator_zero), na.rm = TRUE)
z_t_avg <- 2 / rowSums(abs(indicator_avg), na.rm = TRUE)

weight_matrix_zero_DMEM_6M <- sweep(indicator_zero, 1, z_t_zero, FUN = "*")
weight_matrix_avg_DMEM_6M <- sweep(indicator_avg, 1, z_t_avg, FUN = "*")

return_matrix_DMEM_6M <- portfolio_data_DMEM_6M %>% select(ends_with("_Return6M_"))
portfolio_returns_zero_DMEM_6M <- rowSums(weight_matrix_zero_DMEM_6M * return_matrix_DMEM_6M, na.rm = TRUE)
portfolio_returns_zero_DMEM_6M <-portfolio_returns_zero_DMEM_6M[-length(portfolio_returns_zero_DMEM_6M)]
portfolio_returns_avg_DMEM_6M <- rowSums(weight_matrix_avg_DMEM_6M * return_matrix_DMEM_6M, na.rm = TRUE)
portfolio_returns_avg_DMEM_6M <- portfolio_returns_avg_DMEM_6M[-length(portfolio_returns_avg_DMEM_6M)]

mean_return_zero <- mean(portfolio_returns_zero_DMEM_6M, na.rm = TRUE)*2
sd_return_zero <- sd(portfolio_returns_zero_DMEM_6M, na.rm = TRUE)*sqrt(2)
skewness_return_zero <- skewness(portfolio_returns_zero_DMEM_6M, na.rm = TRUE)
kurtosis_return_zero <- kurtosis(portfolio_returns_zero_DMEM_6M, na.rm = TRUE)
sharpe_ratio_zero <- mean_return_zero / sd_return_zero

mean_return_avg <- mean(portfolio_returns_avg_DMEM_6M, na.rm = TRUE)*2
sd_return_avg <- sd(portfolio_returns_avg_DMEM_6M, na.rm = TRUE)*sqrt(2)
skewness_return_avg <- skewness(portfolio_returns_avg_DMEM_6M, na.rm = TRUE)
kurtosis_return_avg <- kurtosis(portfolio_returns_avg_DMEM_6M, na.rm = TRUE)
sharpe_ratio_avg <- mean_return_avg / sd_return_avg

portfolio_summary_DMEM_6M <- data.frame(
  Portfolio = c("Carry Timing (Zero)", "Carry Timing (Avg)"),
  Mean_Return = round(c(mean_return_zero, mean_return_avg), 2),
  Return_SD = round(c(sd_return_zero, sd_return_avg), 2),
  Skewness = round(c(skewness_return_zero, skewness_return_avg), 2),
  Kurtosis = round(c(kurtosis_return_zero, kurtosis_return_avg), 2),
  Sharpe_Ratio = round(c(sharpe_ratio_zero, sharpe_ratio_avg), 2)
)

print(portfolio_summary_DMEM_6M)