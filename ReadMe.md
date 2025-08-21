{\rtf1\ansi\ansicpg1252\cocoartf2822
\cocoatextscaling0\cocoaplatform0{\fonttbl\f0\fnil\fcharset0 .AppleSystemUIFontMonospaced-Regular;}
{\colortbl;\red255\green255\blue255;\red135\green5\blue129;\red0\green0\blue0;\red0\green0\blue0;
}
{\*\expandedcolortbl;;\cssrgb\c60784\c13725\c57647;\csgray\c0;\cssrgb\c0\c0\c0;
}
\paperw11900\paperh16840\margl1440\margr1440\vieww29200\viewh18400\viewkind0
\pard\tx560\tx1120\tx1680\tx2240\tx2800\tx3360\tx3920\tx4480\tx5040\tx5600\tx6160\tx6720\pardirnatural\partightenfactor0

\f0\fs26 \cf2 # Carry Trade Thesis Code\cf3 \
\
This repository contains the code used for my Master's thesis on currency carry trades in developed and emerging markets.  \
The scripts implement data preparation, strategy construction, and performance evaluation.\
\
\cf2 ## Data\cf3 \
The analysis relies on exchange rate and forward rate data obtained from Bloomberg.  \
Due to licensing restrictions, raw data cannot be shared here.  \
\
\cf2 ## Reproducibility\cf3 \
With access to the same Bloomberg data, the code can be used to fully replicate the results presented in the thesis.\
\
\cf2 ## Structure\
\cf4 The files: Code.R (first subperiod), Code_2.R (second subperiod) and Code_3.R (full period) calculate the carry, return and volatilites for each currency\
The files: Portfolio.R (first subperiod), Portfolio_2.R (second subperiod) and Portfolio_3.R (full period) calculate the Carry1M, Carry1-12 and equal-weighted portfolios\
The files: Carry_vs_Return.R (first subperiod), Carry_vs_Return_2.R (second subperiod) and Carry_vs_Return_3.R (full period) plot the cumulative carry against the cumulative return for the Carry1M, Carry3M and Carry6M strategies\
The files: Timing Portfolios.R (first subperiod), Timing Portfolios_2.R (second subperiod) and Timing Portfolios_3.R (full period) calculate the carry timing strategies for each portfolio\
The files: Panel.R (first subperiod), Panel_2.R (second subperiod) and Panel_3.R (full period) calculate the panel regression results with various fixed effects }