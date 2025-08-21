# Carry Trade Thesis Code

This repository contains the code used for my Master's thesis on currency carry trades in developed and emerging markets.  
The scripts implement data preparation, strategy construction, and performance evaluation.

## Data
The analysis relies on exchange rate and forward rate data obtained from Bloomberg.  
Due to licensing restrictions, raw data cannot be shared here.  

## Reproducibility
With access to the same Bloomberg data, the code can be used to fully replicate the results presented in the thesis.

## Structure
The files: Code.R (first subperiod), Code_2.R (second subperiod) and Code_3.R (full period) calculate the carry, return and volatilites for each currency
The files: Portfolio.R (first subperiod), Portfolio_2.R (second subperiod) and Portfolio_3.R (full period) calculate the Carry1M, Carry1-12 and equal-weighted portfolios
The files: Carry_vs_Return.R (first subperiod), Carry_vs_Return_2.R (second subperiod) and Carry_vs_Return_3.R (full period) plot the cumulative carry against the cumulative return for the Carry1M, Carry3M and Carry6M strategies
The files: Timing Portfolios.R (first subperiod), Timing Portfolios_2.R (second subperiod) and Timing Portfolios_3.R (full period) calculate the carry timing strategies for each portfolio
The files: Panel.R (first subperiod), Panel_2.R (second subperiod) and Panel_3.R (full period) calculate the panel regression results with various fixed effects 
