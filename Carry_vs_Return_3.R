source("Portfolios_3.R")
library(ggplot2)
library(dplyr)
library(patchwork)

### 1M
# DM 
carry_long <- (weight_matrix_DM_1M > 0)
carry_long <- rowSums((weight_matrix_DM_1M > 0) * weight_matrix_DM_1M * carry_matrix_DM_1M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_DM_1M < 0) * abs(weight_matrix_DM_1M) * carry_matrix_DM_1M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_DM_1M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_DM_1M$Cumulative_Return <- cumsum(portfolio_results_DM_1M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_DM_1M <- merge(portfolio_results_DM_1M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_DM_1M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# EM 
carry_long <- (weight_matrix_EM_1M > 0)
carry_long <- rowSums((weight_matrix_EM_1M > 0) * weight_matrix_EM_1M * carry_matrix_EM_1M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_EM_1M < 0) * abs(weight_matrix_EM_1M) * carry_matrix_EM_1M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_EM_1M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_EM_1M$Cumulative_Return <- cumsum(portfolio_results_EM_1M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_EM_1M <- merge(portfolio_results_EM_1M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_EM_1M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# DM EM 1M
carry_long <- (weight_matrix_DMEM_1M > 0)
carry_long <- rowSums((weight_matrix_DMEM_1M > 0) * weight_matrix_DMEM_1M * carry_matrix_DMEM_1M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_DMEM_1M < 0) * abs(weight_matrix_DMEM_1M) * carry_matrix_DMEM_1M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_DMEM_1M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_DMEM_1M$Cumulative_Return <- cumsum(portfolio_results_DMEM_1M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_DMEM_1M <- merge(portfolio_results_DMEM_1M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_DMEM_1M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# 3M

# DM
carry_long <- (weight_matrix_DM_3M > 0)
carry_long <- rowSums((weight_matrix_DM_3M > 0) * weight_matrix_DM_3M * carry_matrix_DM_3M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_DM_3M < 0) * abs(weight_matrix_DM_3M) * carry_matrix_DM_3M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_DM_3M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_DM_3M$Cumulative_Return <- cumsum(portfolio_results_DM_3M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_DM_3M <- merge(portfolio_results_DM_3M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_DM_3M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# EM 
carry_long <- (weight_matrix_EM_3M > 0)
carry_long <- rowSums((weight_matrix_EM_3M > 0) * weight_matrix_EM_3M * carry_matrix_EM_3M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_EM_3M < 0) * abs(weight_matrix_EM_3M) * carry_matrix_EM_3M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_EM_3M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_EM_3M$Cumulative_Return <- cumsum(portfolio_results_EM_3M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_EM_3M <- merge(portfolio_results_EM_3M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_EM_3M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# DM EM 3M
carry_long <- (weight_matrix_DMEM_3M > 0)
carry_long <- rowSums((weight_matrix_DMEM_3M > 0) * weight_matrix_DMEM_3M * carry_matrix_DMEM_3M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_DMEM_3M < 0) * abs(weight_matrix_DMEM_3M) * carry_matrix_DMEM_3M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_DMEM_3M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_DMEM_3M$Cumulative_Return <- cumsum(portfolio_results_DMEM_3M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_DMEM_3M <- merge(portfolio_results_DMEM_3M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_DMEM_3M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# 6M


# DM
carry_long <- (weight_matrix_DM_6M > 0)
carry_long <- rowSums((weight_matrix_DM_6M > 0) * weight_matrix_DM_6M * carry_matrix_DM_6M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_DM_6M < 0) * abs(weight_matrix_DM_6M) * carry_matrix_DM_6M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_DM_6M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_DM_6M$Cumulative_Return <- cumsum(portfolio_results_DM_6M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_DM_6M <- merge(portfolio_results_DM_6M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_DM_6M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# EM 
carry_long <- (weight_matrix_EM_6M > 0)
carry_long <- rowSums((weight_matrix_EM_6M > 0) * weight_matrix_EM_6M * carry_matrix_EM_6M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_EM_6M < 0) * abs(weight_matrix_EM_6M) * carry_matrix_EM_6M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_EM_6M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_EM_6M$Cumulative_Return <- cumsum(portfolio_results_EM_6M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_EM_6M <- merge(portfolio_results_EM_6M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_EM_6M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))

# DM EM 6M
carry_long <- (weight_matrix_DMEM_6M > 0)
carry_long <- rowSums((weight_matrix_DMEM_6M > 0) * weight_matrix_DMEM_6M * carry_matrix_DMEM_6M, na.rm = TRUE)
carry_short <- rowSums((weight_matrix_DMEM_6M < 0) * abs(weight_matrix_DMEM_6M) * carry_matrix_DMEM_6M, na.rm = TRUE)
carry_portfolio <- carry_long - carry_short 
carry_results <- data.frame(Date = portfolio_data_DMEM_6M$Date, Carry_Trade = carry_portfolio)
# Remove last row to align with portfolio results
carry_results <- carry_results[-nrow(carry_results), ]

portfolio_results_DMEM_6M$Cumulative_Return <- cumsum(portfolio_results_DMEM_6M$Portfolio_Return)
carry_results$Cumulative_Carry <- cumsum(carry_results$Carry_Trade)

# Merge data for plotting
plot_data_DMEM_6M <- merge(portfolio_results_DMEM_6M, carry_results, by = "Date")

# Plot the cumulative excess return and cumulative carry
ggplot(plot_data_DMEM_6M, aes(x = Date)) +
  geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
  geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
  labs(title = "Cumulative Excess Return vs. Cumulative Carry",
       x = "Date",
       y = "Cumulative Return",
       color = "Legend") +
  theme_minimal() +
  scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red"))



############
#Final plot#
############

# Define the function to create individual plots
create_plot <- function(plot_data, title) {
  ggplot(plot_data, aes(x = Date)) +
    geom_line(aes(y = Cumulative_Return, color = "Cumulative Excess Return"), size = 1) +
    geom_line(aes(y = Cumulative_Carry, color = "Cumulative Carry"), size = 1, linetype = "dashed") +
    labs(title = title, x = NULL, y = NULL, color = "Legend") +
    theme_minimal() +
    scale_color_manual(values = c("Cumulative Excess Return" = "blue", "Cumulative Carry" = "red")) +
    theme(legend.position = "none") # Remove individual plot legends
}

# Create individual plots
p1 <- create_plot(plot_data_DM_1M, "DM 1M")
p2 <- create_plot(plot_data_EM_1M, "EM 1M")
p3 <- create_plot(plot_data_DMEM_1M, "DMEM 1M")

p4 <- create_plot(plot_data_DM_3M, "DM 3M")
p5 <- create_plot(plot_data_EM_3M, "EM 3M")
p6 <- create_plot(plot_data_DMEM_3M, "DMEM 3M")

p7 <- create_plot(plot_data_DM_6M, "DM 6M")
p8 <- create_plot(plot_data_EM_6M, "EM 6M")
p9 <- create_plot(plot_data_DMEM_6M, "DMEM 6M")

# Combine all the plots in a 3x3 grid with a single legend
final_plot <- (p1 + p2 + p3) /
  (p4 + p5 + p6) /
  (p7 + p8 + p9) +
  plot_layout(guides = "collect") & 
  theme(
    legend.position = "bottom", # Single legend positioned at the bottom
    plot.title = element_text(size = 10)
  )

# Display the final plot
print(final_plot)
ggsave("final_plot_3.png", final_plot, width = 10, height = 8, dpi = 300)