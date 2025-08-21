library(readxl)
library(dplyr)
library(flextable)

AUD <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/AUD.xlsx")

AUD$Date <- as.Date(AUD$Date)
AUD <- AUD %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

AUD <- AUD %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
AUD_avg_Carry1M <- mean(AUD$Carry1M)*12
AUD_avg_Carry3M <- mean(AUD$Carry3M)*4
AUD_avg_Carry6M <- mean(AUD$Carry6M)*2
AUD_sd_Carry1M <- sd(AUD$Carry1M)*sqrt(12)
AUD_sd_Carry3M <- sd(AUD$Carry3M)*sqrt(4)
AUD_sd_Carry6M <- sd(AUD$Carry6M)*sqrt(2)
# adapted returns
AUD_avg_ret1M_ <- mean(AUD$Return1M_, na.rm = TRUE)*12
AUD_avg_ret3M_ <- mean(AUD$Return3M_, na.rm = TRUE)*4
AUD_avg_ret6M_ <- mean(AUD$Return6M_, na.rm = TRUE)*2
AUD_sd_ret1M_ <- sd(AUD$Return1M_, na.rm = TRUE)*sqrt(12)
AUD_sd_ret3M_ <- sd(AUD$Return3M_, na.rm = TRUE)*sqrt(4)
AUD_sd_ret6M_ <- sd(AUD$Return6M_, na.rm = TRUE)*sqrt(2)


CAD <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/CAD.xlsx")

CAD$Date <- as.Date(CAD$Date)
CAD <- CAD %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

CAD <- CAD %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
CAD_avg_Carry1M <- mean(CAD$Carry1M)*12
CAD_avg_Carry3M <- mean(CAD$Carry3M)*4
CAD_avg_Carry6M <- mean(CAD$Carry6M)*2
CAD_sd_Carry1M <- sd(CAD$Carry1M)*sqrt(12)
CAD_sd_Carry3M <- sd(CAD$Carry3M)*sqrt(4)
CAD_sd_Carry6M <- sd(CAD$Carry6M)*sqrt(2)
# adapted returns
CAD_avg_ret1M_ <- mean(CAD$Return1M_, na.rm = TRUE)*12
CAD_avg_ret3M_ <- mean(CAD$Return3M_, na.rm = TRUE)*4
CAD_avg_ret6M_ <- mean(CAD$Return6M_, na.rm = TRUE)*2
CAD_sd_ret1M_ <- sd(CAD$Return1M_, na.rm = TRUE)*sqrt(12)
CAD_sd_ret3M_ <- sd(CAD$Return3M_, na.rm = TRUE)*sqrt(4)
CAD_sd_ret6M_ <- sd(CAD$Return6M_, na.rm = TRUE)*sqrt(2)

DKK <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/DKK.xlsx")

DKK$Date <- as.Date(DKK$Date)
DKK <- DKK %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

DKK <- DKK %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
DKK_avg_Carry1M <- mean(DKK$Carry1M)*12
DKK_avg_Carry3M <- mean(DKK$Carry3M)*4
DKK_avg_Carry6M <- mean(DKK$Carry6M)*2
DKK_sd_Carry1M <- sd(DKK$Carry1M)*sqrt(12)
DKK_sd_Carry3M <- sd(DKK$Carry3M)*sqrt(4)
DKK_sd_Carry6M <- sd(DKK$Carry6M)*sqrt(2)
# adapted returns
DKK_avg_ret1M_ <- mean(DKK$Return1M_, na.rm = TRUE)*12
DKK_avg_ret3M_ <- mean(DKK$Return3M_, na.rm = TRUE)*4
DKK_avg_ret6M_ <- mean(DKK$Return6M_, na.rm = TRUE)*2
DKK_sd_ret1M_ <- sd(DKK$Return1M_, na.rm = TRUE)*sqrt(12)
DKK_sd_ret3M_ <- sd(DKK$Return3M_, na.rm = TRUE)*sqrt(4)
DKK_sd_ret6M_ <- sd(DKK$Return6M_, na.rm = TRUE)*sqrt(2)

EUR <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/EUR.xlsx")

EUR$Date <- as.Date(EUR$Date)
EUR <- EUR %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

EUR <- EUR %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
EUR_avg_Carry1M <- mean(EUR$Carry1M)*12
EUR_avg_Carry3M <- mean(EUR$Carry3M)*4
EUR_avg_Carry6M <- mean(EUR$Carry6M)*2
EUR_sd_Carry1M <- sd(EUR$Carry1M)*sqrt(12)
EUR_sd_Carry3M <- sd(EUR$Carry3M)*sqrt(4)
EUR_sd_Carry6M <- sd(EUR$Carry6M)*sqrt(2)
# adapted returns
EUR_avg_ret1M_ <- mean(EUR$Return1M_, na.rm = TRUE)*12
EUR_avg_ret3M_ <- mean(EUR$Return3M_, na.rm = TRUE)*4
EUR_avg_ret6M_ <- mean(EUR$Return6M_, na.rm = TRUE)*2
EUR_sd_ret1M_ <- sd(EUR$Return1M_, na.rm = TRUE)*sqrt(12)
EUR_sd_ret3M_ <- sd(EUR$Return3M_, na.rm = TRUE)*sqrt(4)
EUR_sd_ret6M_ <- sd(EUR$Return6M_, na.rm = TRUE)*sqrt(2)

JPY <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/JPY.xlsx")

JPY$Date <- as.Date(JPY$Date)
JPY <- JPY %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

JPY <- JPY %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
JPY_avg_Carry1M <- mean(JPY$Carry1M)*12
JPY_avg_Carry3M <- mean(JPY$Carry3M)*4
JPY_avg_Carry6M <- mean(JPY$Carry6M)*2
JPY_sd_Carry1M <- sd(JPY$Carry1M)*sqrt(12)
JPY_sd_Carry3M <- sd(JPY$Carry3M)*sqrt(4)
JPY_sd_Carry6M <- sd(JPY$Carry6M)*sqrt(2)
# adapted returns
JPY_avg_ret1M_ <- mean(JPY$Return1M_, na.rm = TRUE)*12
JPY_avg_ret3M_ <- mean(JPY$Return3M_, na.rm = TRUE)*4
JPY_avg_ret6M_ <- mean(JPY$Return6M_, na.rm = TRUE)*2
JPY_sd_ret1M_ <- sd(JPY$Return1M_, na.rm = TRUE)*sqrt(12)
JPY_sd_ret3M_ <- sd(JPY$Return3M_, na.rm = TRUE)*sqrt(4)
JPY_sd_ret6M_ <- sd(JPY$Return6M_, na.rm = TRUE)*sqrt(2)

NZD <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/NZD.xlsx")

NZD$Date <- as.Date(NZD$Date)
NZD <- NZD %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

NZD <- NZD %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
NZD_avg_Carry1M <- mean(NZD$Carry1M)*12
NZD_avg_Carry3M <- mean(NZD$Carry3M)*4
NZD_avg_Carry6M <- mean(NZD$Carry6M)*2
NZD_sd_Carry1M <- sd(NZD$Carry1M)*sqrt(12)
NZD_sd_Carry3M <- sd(NZD$Carry3M)*sqrt(4)
NZD_sd_Carry6M <- sd(NZD$Carry6M)*sqrt(2)
# adapted returns
NZD_avg_ret1M_ <- mean(NZD$Return1M_, na.rm = TRUE)*12
NZD_avg_ret3M_ <- mean(NZD$Return3M_, na.rm = TRUE)*4
NZD_avg_ret6M_ <- mean(NZD$Return6M_, na.rm = TRUE)*2
NZD_sd_ret1M_ <- sd(NZD$Return1M_, na.rm = TRUE)*sqrt(12)
NZD_sd_ret3M_ <- sd(NZD$Return3M_, na.rm = TRUE)*sqrt(4)
NZD_sd_ret6M_ <- sd(NZD$Return6M_, na.rm = TRUE)*sqrt(2)

NOK <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/NOK.xlsx")

NOK$Date <- as.Date(NOK$Date)
NOK <- NOK %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

NOK <- NOK %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
NOK_avg_Carry1M <- mean(NOK$Carry1M)*12
NOK_avg_Carry3M <- mean(NOK$Carry3M)*4
NOK_avg_Carry6M <- mean(NOK$Carry6M)*2
NOK_sd_Carry1M <- sd(NOK$Carry1M)*sqrt(12)
NOK_sd_Carry3M <- sd(NOK$Carry3M)*sqrt(4)
NOK_sd_Carry6M <- sd(NOK$Carry6M)*sqrt(2)
# adapted returns
NOK_avg_ret1M_ <- mean(NOK$Return1M_, na.rm = TRUE)*12
NOK_avg_ret3M_ <- mean(NOK$Return3M_, na.rm = TRUE)*4
NOK_avg_ret6M_ <- mean(NOK$Return6M_, na.rm = TRUE)*2
NOK_sd_ret1M_ <- sd(NOK$Return1M_, na.rm = TRUE)*sqrt(12)
NOK_sd_ret3M_ <- sd(NOK$Return3M_, na.rm = TRUE)*sqrt(4)
NOK_sd_ret6M_ <- sd(NOK$Return6M_, na.rm = TRUE)*sqrt(2)

SEK <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/SEK.xlsx")

SEK$Date <- as.Date(SEK$Date)
SEK <- SEK %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

SEK <- SEK %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
SEK_avg_Carry1M <- mean(SEK$Carry1M)*12
SEK_avg_Carry3M <- mean(SEK$Carry3M)*4
SEK_avg_Carry6M <- mean(SEK$Carry6M)*2
SEK_sd_Carry1M <- sd(SEK$Carry1M)*sqrt(12)
SEK_sd_Carry3M <- sd(SEK$Carry3M)*sqrt(4)
SEK_sd_Carry6M <- sd(SEK$Carry6M)*sqrt(2)
# adapted returns
SEK_avg_ret1M_ <- mean(SEK$Return1M_, na.rm = TRUE)*12
SEK_avg_ret3M_ <- mean(SEK$Return3M_, na.rm = TRUE)*4
SEK_avg_ret6M_ <- mean(SEK$Return6M_, na.rm = TRUE)*2
SEK_sd_ret1M_ <- sd(SEK$Return1M_, na.rm = TRUE)*sqrt(12)
SEK_sd_ret3M_ <- sd(SEK$Return3M_, na.rm = TRUE)*sqrt(4)
SEK_sd_ret6M_ <- sd(SEK$Return6M_, na.rm = TRUE)*sqrt(2)

CHF <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/CHF.xlsx")

CHF$Date <- as.Date(CHF$Date)
CHF <- CHF %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

CHF <- CHF %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
CHF_avg_Carry1M <- mean(CHF$Carry1M)*12
CHF_avg_Carry3M <- mean(CHF$Carry3M)*4
CHF_avg_Carry6M <- mean(CHF$Carry6M)*2
CHF_sd_Carry1M <- sd(CHF$Carry1M)*sqrt(12)
CHF_sd_Carry3M <- sd(CHF$Carry3M)*sqrt(4)
CHF_sd_Carry6M <- sd(CHF$Carry6M)*sqrt(2)
# adapted returns
CHF_avg_ret1M_ <- mean(CHF$Return1M_, na.rm = TRUE)*12
CHF_avg_ret3M_ <- mean(CHF$Return3M_, na.rm = TRUE)*4
CHF_avg_ret6M_ <- mean(CHF$Return6M_, na.rm = TRUE)*2
CHF_sd_ret1M_ <- sd(CHF$Return1M_, na.rm = TRUE)*sqrt(12)
CHF_sd_ret3M_ <- sd(CHF$Return3M_, na.rm = TRUE)*sqrt(4)
CHF_sd_ret6M_ <- sd(CHF$Return6M_, na.rm = TRUE)*sqrt(2)

GBP <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/GBP.xlsx")

GBP$Date <- as.Date(GBP$Date)
GBP <- GBP %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

GBP <- GBP %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
GBP_avg_Carry1M <- mean(GBP$Carry1M)*12
GBP_avg_Carry3M <- mean(GBP$Carry3M)*4
GBP_avg_Carry6M <- mean(GBP$Carry6M)*2
GBP_sd_Carry1M <- sd(GBP$Carry1M)*sqrt(12)
GBP_sd_Carry3M <- sd(GBP$Carry3M)*sqrt(4)
GBP_sd_Carry6M <- sd(GBP$Carry6M)*sqrt(2)
# adapted returns
GBP_avg_ret1M_ <- mean(GBP$Return1M_, na.rm = TRUE)*12
GBP_avg_ret3M_ <- mean(GBP$Return3M_, na.rm = TRUE)*4
GBP_avg_ret6M_ <- mean(GBP$Return6M_, na.rm = TRUE)*2
GBP_sd_ret1M_ <- sd(GBP$Return1M_, na.rm = TRUE)*sqrt(12)
GBP_sd_ret3M_ <- sd(GBP$Return3M_, na.rm = TRUE)*sqrt(4)
GBP_sd_ret6M_ <- sd(GBP$Return6M_, na.rm = TRUE)*sqrt(2)


# Table till 2012; Forward 1 Month; returns adapted
currency <- c("Australia", "Canada", "Denmark", "Euro", "Japan", "New Zealand", "Norway", "Sweden","Switzerland","UK")
mean_carry <- c(AUD_avg_Carry1M,CAD_avg_Carry1M,DKK_avg_Carry1M,EUR_avg_Carry1M,JPY_avg_Carry1M, NZD_avg_Carry1M,NOK_avg_Carry1M,SEK_avg_Carry1M,CHF_avg_Carry1M,GBP_avg_Carry1M )
sd_carry <- c(AUD_sd_Carry1M,CAD_sd_Carry1M,DKK_sd_Carry1M,EUR_sd_Carry1M,JPY_sd_Carry1M,NZD_sd_Carry1M, NOK_sd_Carry1M, SEK_sd_Carry1M,CHF_sd_Carry1M, GBP_sd_Carry1M)
mean_return <- c(AUD_avg_ret1M_, CAD_avg_ret1M_, DKK_avg_ret1M_, EUR_avg_ret1M_, JPY_avg_ret1M_, NZD_avg_ret1M_, NOK_avg_ret1M_, SEK_avg_ret1M_, CHF_avg_ret1M_, GBP_avg_ret1M_) 
sd_return <- c(AUD_sd_ret1M_, CAD_sd_ret1M_, DKK_sd_ret1M_, EUR_sd_ret1M_, JPY_sd_ret1M_, NZD_sd_ret1M_, NOK_sd_ret1M_, SEK_sd_ret1M_, CHF_sd_ret1M_, GBP_sd_ret1M_)

# Combine them into a data frame
summary_table <- data.frame(
  Currency = currency,
  Mean_Return = mean_return,
  Return_SD = sd_return,
  Mean_Carry = mean_carry,
  Carry_SD = sd_carry
)
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Print the table
print(summary_table)

# Table till 2012; Forward 3 Month; returns adapted
currency <- c("Australia", "Canada", "Denmark", "Euro", "Japan", "New Zealand", "Norway", "Sweden","Switzerland","UK")
mean_carry <- c(AUD_avg_Carry3M,CAD_avg_Carry3M,DKK_avg_Carry3M,EUR_avg_Carry3M,JPY_avg_Carry3M, NZD_avg_Carry3M,NOK_avg_Carry3M,SEK_avg_Carry3M,CHF_avg_Carry3M,GBP_avg_Carry3M )
sd_carry <- c(AUD_sd_Carry3M,CAD_sd_Carry3M,DKK_sd_Carry3M,EUR_sd_Carry3M,JPY_sd_Carry3M,NZD_sd_Carry3M, NOK_sd_Carry3M, SEK_sd_Carry3M,CHF_sd_Carry3M, GBP_sd_Carry3M)
mean_return <- c(AUD_avg_ret3M_, CAD_avg_ret3M_, DKK_avg_ret3M_, EUR_avg_ret3M_, JPY_avg_ret3M_, NZD_avg_ret3M_, NOK_avg_ret3M_, SEK_avg_ret3M_, CHF_avg_ret3M_, GBP_avg_ret3M_) 
sd_return <- c(AUD_sd_ret3M_, CAD_sd_ret3M_, DKK_sd_ret3M_, EUR_sd_ret3M_, JPY_sd_ret3M_, NZD_sd_ret3M_, NOK_sd_ret3M_, SEK_sd_ret3M_, CHF_sd_ret3M_, GBP_sd_ret3M_)

# Combine them into a data frame
summary_table <- data.frame(
  Currency = currency,
  Mean_Return = mean_return,
  Return_SD = sd_return,
  Mean_Carry = mean_carry,
  Carry_SD = sd_carry
)
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Print the table
print(summary_table)

# Table till 2012; Forward 6 Month; returns adapted
currency <- c("Australia", "Canada", "Denmark", "Euro", "Japan", "New Zealand", "Norway", "Sweden","Switzerland","UK")
mean_carry <- c(AUD_avg_Carry6M,CAD_avg_Carry6M,DKK_avg_Carry6M,EUR_avg_Carry6M,JPY_avg_Carry6M, NZD_avg_Carry6M,NOK_avg_Carry6M,SEK_avg_Carry6M,CHF_avg_Carry6M,GBP_avg_Carry6M )
sd_carry <- c(AUD_sd_Carry6M,CAD_sd_Carry6M,DKK_sd_Carry6M,EUR_sd_Carry6M,JPY_sd_Carry6M,NZD_sd_Carry6M, NOK_sd_Carry6M, SEK_sd_Carry6M,CHF_sd_Carry6M, GBP_sd_Carry6M)
mean_return <- c(AUD_avg_ret6M_, CAD_avg_ret6M_, DKK_avg_ret6M_, EUR_avg_ret6M_, JPY_avg_ret6M_, NZD_avg_ret6M_, NOK_avg_ret6M_, SEK_avg_ret6M_, CHF_avg_ret6M_, GBP_avg_ret6M_) 
sd_return <- c(AUD_sd_ret6M_, CAD_sd_ret6M_, DKK_sd_ret6M_, EUR_sd_ret6M_, JPY_sd_ret6M_, NZD_sd_ret6M_, NOK_sd_ret6M_, SEK_sd_ret6M_, CHF_sd_ret6M_, GBP_sd_ret6M_)

# Combine them into a data frame
summary_table <- data.frame(
  Currency = currency,
  Mean_Return = mean_return,
  Return_SD = sd_return,
  Mean_Carry = mean_carry,
  Carry_SD = sd_carry
)
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Print the table
print(summary_table)

##################
#Emerging markets#
##################

CNY <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/CNY.xlsx")

CNY$Date <- as.Date(CNY$Date)
CNY <- CNY %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

CNY <- CNY %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
CNY_avg_Carry1M <- mean(CNY$Carry1M)*12
CNY_avg_Carry3M <- mean(CNY$Carry3M)*4
CNY_avg_Carry6M <- mean(CNY$Carry6M)*2
CNY_sd_Carry1M <- sd(CNY$Carry1M)*sqrt(12)
CNY_sd_Carry3M <- sd(CNY$Carry3M)*sqrt(4)
CNY_sd_Carry6M <- sd(CNY$Carry6M)*sqrt(2)
# adapted returns
CNY_avg_ret1M_ <- mean(CNY$Return1M_, na.rm = TRUE)*12
CNY_avg_ret3M_ <- mean(CNY$Return3M_, na.rm = TRUE)*4
CNY_avg_ret6M_ <- mean(CNY$Return6M_, na.rm = TRUE)*2
CNY_sd_ret1M_ <- sd(CNY$Return1M_, na.rm = TRUE)*sqrt(12)
CNY_sd_ret3M_ <- sd(CNY$Return3M_, na.rm = TRUE)*sqrt(4)
CNY_sd_ret6M_ <- sd(CNY$Return6M_, na.rm = TRUE)*sqrt(2)

INR <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/INR.xlsx")

INR$Date <- as.Date(INR$Date)
INR <- INR %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

INR <- INR %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100        
        )

#annaulized and in %
INR_avg_Carry1M <- mean(INR$Carry1M)*12
INR_avg_Carry3M <- mean(INR$Carry3M)*4
INR_avg_Carry6M <- mean(INR$Carry6M)*2
INR_sd_Carry1M <- sd(INR$Carry1M)*sqrt(12)
INR_sd_Carry3M <- sd(INR$Carry3M)*sqrt(4)
INR_sd_Carry6M <- sd(INR$Carry6M)*sqrt(2)
# adapted returns
INR_avg_ret1M_ <- mean(INR$Return1M_, na.rm = TRUE)*12
INR_avg_ret3M_ <- mean(INR$Return3M_, na.rm = TRUE)*4
INR_avg_ret6M_ <- mean(INR$Return6M_, na.rm = TRUE)*2
INR_sd_ret1M_ <- sd(INR$Return1M_, na.rm = TRUE)*sqrt(12)
INR_sd_ret3M_ <- sd(INR$Return3M_, na.rm = TRUE)*sqrt(42)
INR_sd_ret6M_ <- sd(INR$Return6M_, na.rm = TRUE)*sqrt(2)

IDR <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/IDR.xlsx")

IDR$Date <- as.Date(IDR$Date)
IDR <- IDR %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

IDR <- IDR %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
IDR_avg_Carry1M <- mean(IDR$Carry1M)*12
IDR_avg_Carry3M <- mean(IDR$Carry3M)*4
IDR_avg_Carry6M <- mean(IDR$Carry6M)*2
IDR_sd_Carry1M <- sd(IDR$Carry1M)*sqrt(12)
IDR_sd_Carry3M <- sd(IDR$Carry3M)*sqrt(4)
IDR_sd_Carry6M <- sd(IDR$Carry6M)*sqrt(2)
# adapted returns
IDR_avg_ret1M_ <- mean(IDR$Return1M_, na.rm = TRUE)*12
IDR_avg_ret3M_ <- mean(IDR$Return3M_, na.rm = TRUE)*4
IDR_avg_ret6M_ <- mean(IDR$Return6M_, na.rm = TRUE)*2
IDR_sd_ret1M_ <- sd(IDR$Return1M_, na.rm = TRUE)*sqrt(12)
IDR_sd_ret3M_ <- sd(IDR$Return3M_, na.rm = TRUE)*sqrt(4)
IDR_sd_ret6M_ <- sd(IDR$Return6M_, na.rm = TRUE)*sqrt(2)

KRW <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/KRW.xlsx")

KRW$Date <- as.Date(KRW$Date)
KRW <- KRW %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

KRW <- KRW %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
KRW_avg_Carry1M <- mean(KRW$Carry1M)*12
KRW_avg_Carry3M <- mean(KRW$Carry3M)*4
KRW_avg_Carry6M <- mean(KRW$Carry6M)*2
KRW_sd_Carry1M <- sd(KRW$Carry1M)*sqrt(12)
KRW_sd_Carry3M <- sd(KRW$Carry3M)*sqrt(4)
KRW_sd_Carry6M <- sd(KRW$Carry6M)*sqrt(2)
# adapted returns
KRW_avg_ret1M_ <- mean(KRW$Return1M_, na.rm = TRUE)*12
KRW_avg_ret3M_ <- mean(KRW$Return3M_, na.rm = TRUE)*4
KRW_avg_ret6M_ <- mean(KRW$Return6M_, na.rm = TRUE)*2
KRW_sd_ret1M_ <- sd(KRW$Return1M_, na.rm = TRUE)*sqrt(12)
KRW_sd_ret3M_ <- sd(KRW$Return3M_, na.rm = TRUE)*sqrt(4)
KRW_sd_ret6M_ <- sd(KRW$Return6M_, na.rm = TRUE)*sqrt(2)

ZAR <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/ZAR.xlsx")

ZAR$Date <- as.Date(ZAR$Date)
ZAR <- ZAR %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

ZAR <- ZAR %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
ZAR_avg_Carry1M <- mean(ZAR$Carry1M)*12
ZAR_avg_Carry3M <- mean(ZAR$Carry3M)*4
ZAR_avg_Carry6M <- mean(ZAR$Carry6M)*2
ZAR_sd_Carry1M <- sd(ZAR$Carry1M)*sqrt(12)
ZAR_sd_Carry3M <- sd(ZAR$Carry3M)*sqrt(4)
ZAR_sd_Carry6M <- sd(ZAR$Carry6M)*sqrt(2)
# adapted returns
ZAR_avg_ret1M_ <- mean(ZAR$Return1M_, na.rm = TRUE)*12
ZAR_avg_ret3M_ <- mean(ZAR$Return3M_, na.rm = TRUE)*4
ZAR_avg_ret6M_ <- mean(ZAR$Return6M_, na.rm = TRUE)*2
ZAR_sd_ret1M_ <- sd(ZAR$Return1M_, na.rm = TRUE)*sqrt(12)
ZAR_sd_ret3M_ <- sd(ZAR$Return3M_, na.rm = TRUE)*sqrt(4)
ZAR_sd_ret6M_ <- sd(ZAR$Return6M_, na.rm = TRUE)*sqrt(2)

ARS <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/ARS.xlsx")

ARS$Date <- as.Date(ARS$Date)
ARS <- ARS %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

ARS <- ARS %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
ARS_avg_Carry1M <- mean(ARS$Carry1M)*12
ARS_avg_Carry3M <- mean(ARS$Carry3M)*4
ARS_avg_Carry6M <- mean(ARS$Carry6M)*2
ARS_sd_Carry1M <- sd(ARS$Carry1M)*sqrt(12)
ARS_sd_Carry3M <- sd(ARS$Carry3M)*sqrt(4)
ARS_sd_Carry6M <- sd(ARS$Carry6M)*sqrt(2)
# adapted returns
ARS_avg_ret1M_ <- mean(ARS$Return1M_, na.rm = TRUE)*12
ARS_avg_ret3M_ <- mean(ARS$Return3M_, na.rm = TRUE)*4
ARS_avg_ret6M_ <- mean(ARS$Return6M_, na.rm = TRUE)*2
ARS_sd_ret1M_ <- sd(ARS$Return1M_, na.rm = TRUE)*sqrt(12)
ARS_sd_ret3M_ <- sd(ARS$Return3M_, na.rm = TRUE)*sqrt(4)
ARS_sd_ret6M_ <- sd(ARS$Return6M_, na.rm = TRUE)*sqrt(2)

COP <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/COP.xlsx")

COP$Date <- as.Date(COP$Date)
COP <- COP %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

COP <- COP %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
COP_avg_Carry1M <- mean(COP$Carry1M)*12
COP_avg_Carry3M <- mean(COP$Carry3M)*4
COP_avg_Carry6M <- mean(COP$Carry6M)*2
COP_sd_Carry1M <- sd(COP$Carry1M)*sqrt(12)
COP_sd_Carry3M <- sd(COP$Carry3M)*sqrt(4)
COP_sd_Carry6M <- sd(COP$Carry6M)*sqrt(2)
# adapted returns
COP_avg_ret1M_ <- mean(COP$Return1M_, na.rm = TRUE)*12
COP_avg_ret3M_ <- mean(COP$Return3M_, na.rm = TRUE)*4
COP_avg_ret6M_ <- mean(COP$Return6M_, na.rm = TRUE)*2
COP_sd_ret1M_ <- sd(COP$Return1M_, na.rm = TRUE)*sqrt(12)
COP_sd_ret3M_ <- sd(COP$Return3M_, na.rm = TRUE)*sqrt(4)
COP_sd_ret6M_ <- sd(COP$Return6M_, na.rm = TRUE)*sqrt(2)

BRL <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/BRL.xlsx")

BRL$Date <- as.Date(BRL$Date)
BRL <- BRL %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

BRL <- BRL %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100
         )

#annaulized and in %
BRL_avg_Carry1M <- mean(BRL$Carry1M)*12
BRL_avg_Carry3M <- mean(BRL$Carry3M)*4
BRL_avg_Carry6M <- mean(BRL$Carry6M)*2
BRL_sd_Carry1M <- sd(BRL$Carry1M)*sqrt(12)
BRL_sd_Carry3M <- sd(BRL$Carry3M)*sqrt(4)
BRL_sd_Carry6M <- sd(BRL$Carry6M)*sqrt(2)
# adapted returns
BRL_avg_ret1M_ <- mean(BRL$Return1M_, na.rm = TRUE)*12
BRL_avg_ret3M_ <- mean(BRL$Return3M_, na.rm = TRUE)*4
BRL_avg_ret6M_ <- mean(BRL$Return6M_, na.rm = TRUE)*2
BRL_sd_ret1M_ <- sd(BRL$Return1M_, na.rm = TRUE)*sqrt(12)
BRL_sd_ret3M_ <- sd(BRL$Return3M_, na.rm = TRUE)*sqrt(4)
BRL_sd_ret6M_ <- sd(BRL$Return6M_, na.rm = TRUE)*sqrt(2)

MXN <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/MXN.xlsx")

MXN$Date <- as.Date(MXN$Date)
MXN <- MXN %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

MXN <- MXN %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
MXN_avg_Carry1M <- mean(MXN$Carry1M)*12
MXN_avg_Carry3M <- mean(MXN$Carry3M)*4
MXN_avg_Carry6M <- mean(MXN$Carry6M)*2
MXN_sd_Carry1M <- sd(MXN$Carry1M)*sqrt(12)
MXN_sd_Carry3M <- sd(MXN$Carry3M)*sqrt(4)
MXN_sd_Carry6M <- sd(MXN$Carry6M)*sqrt(2)
# adapted returns
MXN_avg_ret1M_ <- mean(MXN$Return1M_, na.rm = TRUE)*12
MXN_avg_ret3M_ <- mean(MXN$Return3M_, na.rm = TRUE)*4
MXN_avg_ret6M_ <- mean(MXN$Return6M_, na.rm = TRUE)*2
MXN_sd_ret1M_ <- sd(MXN$Return1M_, na.rm = TRUE)*sqrt(12)
MXN_sd_ret3M_ <- sd(MXN$Return3M_, na.rm = TRUE)*sqrt(4)
MXN_sd_ret6M_ <- sd(MXN$Return6M_, na.rm = TRUE)*sqrt(2)

RUB <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/RUB.xlsx")

RUB$Date <- as.Date(RUB$Date)
RUB <- RUB %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

RUB <- RUB %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
RUB_avg_Carry1M <- mean(RUB$Carry1M)*12
RUB_avg_Carry3M <- mean(RUB$Carry3M)*4
RUB_avg_Carry6M <- mean(RUB$Carry6M)*2
RUB_sd_Carry1M <- sd(RUB$Carry1M)*sqrt(12)
RUB_sd_Carry3M <- sd(RUB$Carry3M)*sqrt(4)
RUB_sd_Carry6M <- sd(RUB$Carry6M)*sqrt(2)
# adapted returns
RUB_avg_ret1M_ <- mean(RUB$Return1M_, na.rm = TRUE)*12
RUB_avg_ret3M_ <- mean(RUB$Return3M_, na.rm = TRUE)*4
RUB_avg_ret6M_ <- mean(RUB$Return6M_, na.rm = TRUE)*2
RUB_sd_ret1M_ <- sd(RUB$Return1M_, na.rm = TRUE)*sqrt(12)
RUB_sd_ret3M_ <- sd(RUB$Return3M_, na.rm = TRUE)*sqrt(4)
RUB_sd_ret6M_ <- sd(RUB$Return6M_, na.rm = TRUE)*sqrt(2)

TRY <- read_xlsx("/Users/marvinwaraschitz/Desktop/QFIN/Masterarbeit/Daten/TRY.xlsx")

TRY$Date <- as.Date(TRY$Date)
TRY <- TRY %>% 
  filter(Date >= as.Date("1986-03-31") & Date <= as.Date("2012-10-01"))

TRY <- TRY %>%
  mutate(Carry1M = ((Spot-Forward1M)/Forward1M)*100,
         Carry3M = ((Spot-Forward3M)/Forward3M)*100,
         Carry6M = ((Spot-Forward6M)/Forward6M)*100,
         Return1M_ = ((lead(Spot) - Forward1M) / Forward1M)*100,
         Return3M_ = ((lead(Spot, n=3) - Forward3M) / Forward3M)*100,
         Return6M_ = ((lead(Spot, n=6) - Forward6M) / Forward6M)*100)

#annaulized and in %
TRY_avg_Carry1M <- mean(TRY$Carry1M)*12
TRY_avg_Carry3M <- mean(TRY$Carry3M)*4
TRY_avg_Carry6M <- mean(TRY$Carry6M)*2
TRY_sd_Carry1M <- sd(TRY$Carry1M)*sqrt(12)
TRY_sd_Carry3M <- sd(TRY$Carry3M)*sqrt(4)
TRY_sd_Carry6M <- sd(TRY$Carry6M)*sqrt(2)
# adapted returns
TRY_avg_ret1M_ <- mean(TRY$Return1M_, na.rm = TRUE)*12
TRY_avg_ret3M_ <- mean(TRY$Return3M_, na.rm = TRUE)*4
TRY_avg_ret6M_ <- mean(TRY$Return6M_, na.rm = TRUE)*2
TRY_sd_ret1M_ <- sd(TRY$Return1M_, na.rm = TRUE)*sqrt(12)
TRY_sd_ret3M_ <- sd(TRY$Return3M_, na.rm = TRUE)*sqrt(4)
TRY_sd_ret6M_ <- sd(TRY$Return6M_, na.rm = TRUE)*sqrt(2)

# Table till 2012; Forward 1 Month; returns adapted
currency <- c("China", "India", "Indonesia", "South Korea", "South Africa", "Argentina", "Colombia", "Brazil","Mexico","Russia","Turkey")
mean_carry <- c(CNY_avg_Carry1M,INR_avg_Carry1M,IDR_avg_Carry1M,KRW_avg_Carry1M, ZAR_avg_Carry1M,ARS_avg_Carry1M, COP_avg_Carry1M,BRL_avg_Carry1M,MXN_avg_Carry1M,RUB_avg_Carry1M,TRY_avg_Carry1M)
sd_carry <- c(CNY_sd_Carry1M,INR_sd_Carry1M,IDR_sd_Carry1M,KRW_sd_Carry1M, ZAR_sd_Carry1M,ARS_sd_Carry1M, COP_sd_Carry1M,BRL_sd_Carry1M,MXN_sd_Carry1M,RUB_sd_Carry1M,TRY_sd_Carry1M)
mean_return <- c(CNY_avg_ret1M_,INR_avg_ret1M_,IDR_avg_ret1M_,KRW_avg_ret1M_, ZAR_avg_ret1M_,ARS_avg_ret1M_, COP_avg_ret1M_,BRL_avg_ret1M_,MXN_avg_ret1M_,RUB_avg_ret1M_,TRY_avg_ret1M_) 
sd_return <- c(CNY_sd_ret1M_,INR_sd_ret1M_,IDR_sd_ret1M_,KRW_sd_ret1M_, ZAR_sd_ret1M_,ARS_sd_ret1M_, COP_sd_ret1M_,BRL_sd_ret1M_,MXN_sd_ret1M_,RUB_sd_ret1M_,TRY_sd_ret1M_)

# Combine them into a data frame
summary_table <- data.frame(
  Currency = currency,
  Mean_Return = mean_return,
  Return_SD = sd_return,
  Mean_Carry = mean_carry,
  Carry_SD = sd_carry
)
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Print the table
print(summary_table)


# Table till 2012; Forward 3 Month; returns adapted
currency <- c("China", "India", "Indonesia", "South Korea", "South Africa", "Argentina", "Colombia", "Brazil","Mexico","Russia","Turkey")
mean_carry <- c(CNY_avg_Carry3M,INR_avg_Carry3M,IDR_avg_Carry3M,KRW_avg_Carry3M, ZAR_avg_Carry3M,ARS_avg_Carry3M, COP_avg_Carry3M,BRL_avg_Carry3M,MXN_avg_Carry3M,RUB_avg_Carry3M,TRY_avg_Carry3M)
sd_carry <- c(CNY_sd_Carry3M,INR_sd_Carry3M,IDR_sd_Carry3M,KRW_sd_Carry3M, ZAR_sd_Carry3M,ARS_sd_Carry3M, COP_sd_Carry3M,BRL_sd_Carry3M,MXN_sd_Carry3M, RUB_sd_Carry3M,TRY_sd_Carry3M)
mean_return <- c(CNY_avg_ret3M_,INR_avg_ret3M_,IDR_avg_ret3M_,KRW_avg_ret3M_, ZAR_avg_ret3M_,ARS_avg_ret3M_, COP_avg_ret3M_,BRL_avg_ret3M_,MXN_avg_ret3M_,RUB_avg_ret3M_,TRY_avg_ret3M_) 
sd_return <- c(CNY_sd_ret3M_,INR_sd_ret3M_,IDR_sd_ret3M_,KRW_sd_ret3M_, ZAR_sd_ret3M_,ARS_sd_ret3M_, COP_sd_ret3M_,BRL_sd_ret3M_,MXN_sd_ret3M_,RUB_sd_ret3M_,TRY_sd_ret3M_)

# Combine them into a data frame
summary_table <- data.frame(
  Currency = currency,
  Mean_Return = mean_return,
  Return_SD = sd_return,
  Mean_Carry = mean_carry,
  Carry_SD = sd_carry
)
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Print the table
print(summary_table)

# Table till 2012; Forward 6 Month; returns adapted
currency <- c("China", "India", "Indonesia", "South Korea", "South Africa", "Argentina", "Colombia", "Brazil","Mexico","Russia","Turkey")
mean_carry <- c(CNY_avg_Carry6M,INR_avg_Carry6M,IDR_avg_Carry6M,KRW_avg_Carry6M, ZAR_avg_Carry6M,ARS_avg_Carry6M, COP_avg_Carry6M,BRL_avg_Carry6M,MXN_avg_Carry6M,RUB_avg_Carry6M,TRY_avg_Carry6M)
sd_carry <- c(CNY_sd_Carry6M,INR_sd_Carry6M,IDR_sd_Carry6M,KRW_sd_Carry6M, ZAR_sd_Carry6M,ARS_sd_Carry6M, COP_sd_Carry6M,BRL_sd_Carry6M,MXN_sd_Carry6M,RUB_sd_Carry6M,TRY_sd_Carry6M)
mean_return <- c(CNY_avg_ret6M_,INR_avg_ret6M_,IDR_avg_ret6M_,KRW_avg_ret6M_, ZAR_avg_ret6M_,ARS_avg_ret6M_, COP_avg_ret6M_,BRL_avg_ret6M_,MXN_avg_ret6M_,RUB_avg_ret6M_,TRY_avg_ret6M_) 
sd_return <- c(CNY_sd_ret6M_,INR_sd_ret6M_,IDR_sd_ret6M_,KRW_sd_ret6M_, ZAR_sd_ret6M_,ARS_sd_ret6M_, COP_sd_ret6M_,BRL_sd_ret6M_,MXN_sd_ret6M_,RUB_sd_ret6M_,TRY_sd_ret6M_)

# Combine them into a data frame
summary_table <- data.frame(
  Currency = currency,
  Mean_Return = mean_return,
  Return_SD = sd_return,
  Mean_Carry = mean_carry,
  Carry_SD = sd_carry
)
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Print the table
print(summary_table)


# Runden der numerischen Werte
summary_table <- summary_table %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

# Erstelle die Flextable
ft <- flextable(summary_table)

# Optische Anpassungen der Tabelle
ft <- ft %>%
  theme_vanilla() %>% # Schlichtes Design
  align(align = "center", part = "all") %>% # Zentriere alle Werte
  set_header_labels(
    Currency = "Currency",
    Mean_Return = "Mean Return",
    Return_SD = "Return SD",
    Mean_Carry = "Mean Carry",
    Carry_SD = "Carry SD"
  ) %>%
  autofit() # Passe die Breite der Spalten an den Inhalt an

# Exportiere die Tabelle als Word-Dokument
save_as_docx(ft, path = "Carry_Summary_Table.docx")

# Hinweis: Öffne "Carry_Summary_Table.docx", um die formatierte Tabelle in Word zu sehen.