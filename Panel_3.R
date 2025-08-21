source("Code_3.R")

library(dplyr)
library(tidyr)
library(plm)  
library(lmtest)
library(sandwich)


currencies <- c("AUD", "CAD", "DKK", "EUR", "JPY", "NZD", "NOK", "SEK", "CHF", "GBP")

all_data_DM_1M <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry1M, Return1M_) %>% arrange(Date)
  colnames(data) <- c("Date", "Carry1M", "Return1M")
  data$Currency <- curr
  return(data)
})

panel_data_DM_1M <- bind_rows(all_data_DM_1M) %>%
  arrange(Date, Currency) 

panel_data_DM_1M <- panel_data_DM_1M %>%
  filter(!is.na(Return1M))

pdata_DM_1M <- pdata.frame(panel_data_DM_1M, index = c("Currency", "Date"))

reg_none_DM_1M <- plm(Return1M ~ Carry1M, data = pdata_DM_1M, model = "pooling")
reg_asset_DM_1M <- plm(Return1M ~ Carry1M, data = pdata_DM_1M, model = "within", effect = "individual")
reg_time_DM_1M <- plm(Return1M ~ Carry1M, data = pdata_DM_1M, model = "within", effect = "time")
reg_both_DM_1M <- plm(Return1M ~ Carry1M, data = pdata_DM_1M, model = "within", effect = "twoways")

# Newey-West corrected t-stats (lag = 0 for 1M overlap)
nw_none_DM_1M  <- coeftest(reg_none_DM_1M,  vcovNW(reg_none_DM_1M,  lag = 0, type = "HC0"))
nw_asset_DM_1M <- coeftest(reg_asset_DM_1M, vcovNW(reg_asset_DM_1M, lag = 0, type = "HC0"))
nw_time_DM_1M  <- coeftest(reg_time_DM_1M,  vcovNW(reg_time_DM_1M,  lag = 0, type = "HC0"))
nw_both_DM_1M  <- coeftest(reg_both_DM_1M,  vcovNW(reg_both_DM_1M,  lag = 0, type = "HC0"))

print(nw_none_DM_1M)
print(nw_asset_DM_1M)
print(nw_time_DM_1M)
print(nw_both_DM_1M)

all_data_DM_3M <- lapply(currencies, function(curr) {
  data <- get(curr) %>%
    select(Date, Carry3M, Return3M_) %>%
    arrange(Date)
  colnames(data) <- c("Date", "Carry3M", "Return3M")
  data$Currency <- curr
  return(data)
})

panel_data_DM_3M <- bind_rows(all_data_DM_3M) %>%
  arrange(Date, Currency) %>%
  filter(!is.na(Return3M))

pdata_DM_3M <- pdata.frame(panel_data_DM_3M, index = c("Currency", "Date"))

reg_none_DM_3M  <- plm(Return3M ~ Carry3M, data = pdata_DM_3M, model = "pooling")
reg_asset_DM_3M <- plm(Return3M ~ Carry3M, data = pdata_DM_3M, model = "within", effect = "individual")
reg_time_DM_3M  <- plm(Return3M ~ Carry3M, data = pdata_DM_3M, model = "within", effect = "time")
reg_both_DM_3M  <- plm(Return3M ~ Carry3M, data = pdata_DM_3M, model = "within", effect = "twoways")

# Newey-West corrected t-stats (lag = 2 for 3M overlap)
nw_none_DM_3M  <- coeftest(reg_none_DM_3M,  vcovNW(reg_none_DM_3M,  lag = 2, type = "HC0"))
nw_asset_DM_3M <- coeftest(reg_asset_DM_3M, vcovNW(reg_asset_DM_3M, lag = 2, type = "HC0"))
nw_time_DM_3M  <- coeftest(reg_time_DM_3M,  vcovNW(reg_time_DM_3M,  lag = 2, type = "HC0"))
nw_both_DM_3M  <- coeftest(reg_both_DM_3M,  vcovNW(reg_both_DM_3M,  lag = 2, type = "HC0"))

print(nw_none_DM_3M)
print(nw_asset_DM_3M)
print(nw_time_DM_3M)
print(nw_both_DM_3M)


all_data_DM_6M <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry6M, Return6M_) %>% arrange(Date)
  colnames(data) <- c("Date", "Carry6M", "Return6M")
  data$Currency <- curr
  return(data)
})

panel_data_DM_6M <- bind_rows(all_data_DM_6M) %>%
  arrange(Date, Currency) 

panel_data_DM_6M <- panel_data_DM_6M %>%
  filter(!is.na(Return6M))

pdata_DM_6M <- pdata.frame(panel_data_DM_6M, index = c("Currency", "Date"))

reg_none_DM_6M <- plm(Return6M ~ Carry6M, data = pdata_DM_6M, model = "pooling")
reg_asset_DM_6M <- plm(Return6M ~ Carry6M, data = pdata_DM_6M, model = "within", effect = "individual")
reg_time_DM_6M <- plm(Return6M ~ Carry6M, data = pdata_DM_6M, model = "within", effect = "time")
reg_both_DM_6M <- plm(Return6M ~ Carry6M, data = pdata_DM_6M, model = "within", effect = "twoways")

# Newey-West corrected t-stats (lag = 5 for 6M overlap)
nw_none_DM_6M  <- coeftest(reg_none_DM_6M,  vcovNW(reg_none_DM_6M,  lag = 5, type = "HC0"))
nw_asset_DM_6M <- coeftest(reg_asset_DM_6M, vcovNW(reg_asset_DM_6M, lag = 5, type = "HC0"))
nw_time_DM_6M  <- coeftest(reg_time_DM_6M,  vcovNW(reg_time_DM_6M,  lag = 5, type = "HC0"))
nw_both_DM_6M  <- coeftest(reg_both_DM_6M,  vcovNW(reg_both_DM_6M,  lag = 5, type = "HC0"))

print(nw_none_DM_6M)
print(nw_asset_DM_6M)
print(nw_time_DM_6M)
print(nw_both_DM_6M)

# Emerging markets
currencies <- c("CNY", "INR", "KRW", "ZAR", "COP", "BRL", "MXN", "RUB")

all_data_EM_1M <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry1M, Return1M_) %>% arrange(Date)
  colnames(data) <- c("Date", "Carry1M", "Return1M")
  data$Currency <- curr
  return(data)
})

panel_data_EM_1M <- bind_rows(all_data_EM_1M) %>%
  arrange(Date, Currency) 

panel_data_EM_1M <- panel_data_EM_1M %>%
  filter(!is.na(Return1M))

pdata_EM_1M <- pdata.frame(panel_data_EM_1M, index = c("Currency", "Date"))

reg_none_EM_1M <- plm(Return1M ~ Carry1M, data = pdata_EM_1M, model = "pooling")
reg_asset_EM_1M <- plm(Return1M ~ Carry1M, data = pdata_EM_1M, model = "within", effect = "individual")
reg_time_EM_1M <- plm(Return1M ~ Carry1M, data = pdata_EM_1M, model = "within", effect = "time")
reg_both_EM_1M <- plm(Return1M ~ Carry1M, data = pdata_EM_1M, model = "within", effect = "twoways")


# Newey-West corrected t-stats (lag = 0 for 1M overlap)
nw_none_EM_1M  <- coeftest(reg_none_EM_1M,  vcovNW(reg_none_EM_1M,  lag = 0, type = "HC0"))
nw_asset_EM_1M <- coeftest(reg_asset_EM_1M, vcovNW(reg_asset_EM_1M, lag = 0, type = "HC0"))
nw_time_EM_1M  <- coeftest(reg_time_EM_1M,  vcovNW(reg_time_EM_1M,  lag = 0, type = "HC0"))
nw_both_EM_1M  <- coeftest(reg_both_EM_1M,  vcovNW(reg_both_EM_1M,  lag = 0, type = "HC0"))

print(nw_none_EM_1M)
print(nw_asset_EM_1M)
print(nw_time_EM_1M)
print(nw_both_EM_1M)

#fixed_effects_asset <- fixef(reg_asset)
#fixed_effects_time <- fixef(reg_time)

all_data_EM_3M <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry3M, Return3M_) %>% arrange(Date)
  colnames(data) <- c("Date", "Carry3M", "Return3M")
  data$Currency <- curr
  return(data)
})

panel_data_EM_3M <- bind_rows(all_data_EM_3M) %>%
  arrange(Date, Currency) 

panel_data_EM_3M <- panel_data_EM_3M %>%
  filter(!is.na(Return3M))

pdata_EM_3M <- pdata.frame(panel_data_EM_3M, index = c("Currency", "Date"))

reg_none_EM_3M <- plm(Return3M ~ Carry3M, data = pdata_EM_3M, model = "pooling")
reg_asset_EM_3M <- plm(Return3M ~ Carry3M, data = pdata_EM_3M, model = "within", effect = "individual")
reg_time_EM_3M <- plm(Return3M ~ Carry3M, data = pdata_EM_3M, model = "within", effect = "time")
reg_both_EM_3M <- plm(Return3M ~ Carry3M, data = pdata_EM_3M, model = "within", effect = "twoways")

# Newey-West corrected t-stats (lag = 2 for 3M overlap)
nw_none_EM_3M  <- coeftest(reg_none_EM_3M,  vcovNW(reg_none_EM_3M,  lag = 2, type = "HC0"))
nw_asset_EM_3M <- coeftest(reg_asset_EM_3M, vcovNW(reg_asset_EM_3M, lag = 2, type = "HC0"))
nw_time_EM_3M  <- coeftest(reg_time_EM_3M,  vcovNW(reg_time_EM_3M,  lag = 2, type = "HC0"))
nw_both_EM_3M  <- coeftest(reg_both_EM_3M,  vcovNW(reg_both_EM_3M,  lag = 2, type = "HC0"))

print(nw_none_EM_3M)
print(nw_asset_EM_3M)
print(nw_time_EM_3M)
print(nw_both_EM_3M)

all_data_EM_6M <- lapply(currencies, function(curr) {
  data <- get(curr) %>% select(Date, Carry6M, Return6M_) %>% arrange(Date)
  colnames(data) <- c("Date", "Carry6M", "Return6M")
  data$Currency <- curr
  return(data)
})

panel_data_EM_6M <- bind_rows(all_data_EM_6M) %>%
  arrange(Date, Currency) 

panel_data_EM_6M <- panel_data_EM_6M %>%
  filter(!is.na(Return6M))

pdata_EM_6M <- pdata.frame(panel_data_EM_6M, index = c("Currency", "Date"))

reg_none_EM_6M <- plm(Return6M ~ Carry6M, data = pdata_EM_6M, model = "pooling")
reg_asset_EM_6M <- plm(Return6M ~ Carry6M, data = pdata_EM_6M, model = "within", effect = "individual")
reg_time_EM_6M <- plm(Return6M ~ Carry6M, data = pdata_EM_6M, model = "within", effect = "time")
reg_both_EM_6M <- plm(Return6M ~ Carry6M, data = pdata_EM_6M, model = "within", effect = "twoways")

# Newey-West corrected t-stats (lag = 5 for 6M overlap)
nw_none_EM_6M  <- coeftest(reg_none_EM_6M,  vcovNW(reg_none_EM_6M,  lag = 5, type = "HC0"))
nw_asset_EM_6M <- coeftest(reg_asset_EM_6M, vcovNW(reg_asset_EM_6M, lag = 5, type = "HC0"))
nw_time_EM_6M  <- coeftest(reg_time_EM_6M,  vcovNW(reg_time_EM_6M,  lag = 5, type = "HC0"))
nw_both_EM_6M  <- coeftest(reg_both_EM_6M,  vcovNW(reg_both_EM_6M,  lag = 5, type = "HC0"))

print(nw_none_EM_6M)
print(nw_asset_EM_6M)
print(nw_time_EM_6M)
print(nw_both_EM_6M)