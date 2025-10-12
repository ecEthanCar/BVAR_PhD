Ethan Carlson - README

--Project Overview--

This project analyzes and implements the methodology from Bańbura, Giannone, and Reichlin (2010), which demonstrates how Bayesian shrinkage enables estimation of high-dimensional Vector Autoregressions (VARs) without overfitting. Traditional VARs face a critical trade-off: including too few variables risks omitted variable bias (like the famous "price puzzle" in monetary policy analysis), while including too many variables leads to overfitting with limited data. The authors show that appropriately calibrated Bayesian priors—specifically the Minnesota prior implemented through dummy observations—allow models with high variable counts to outperform small VARs in both forecasting and structural analysis.

My implementation replicates the core methodology using over 60 years of U.S. macroeconomic data (1960-2020), focusing on three key variables: employment growth, inflation, and interest rate changes. The empirical results strongly validate the paper's claims, with the Bayesian VAR achieving 40-60% lower root mean squared forecast error (RMSFE) for interest rate forecasting compared to classical VARs. This demonstrates how Bayesian shrinkage successfully balances model flexibility with parameter stability, providing superior forecasting performance even in a relatively parsimonious specification—confirming the approach's value for macroeconomic analysis in data-rich environments.

--Repository Contents--

All figures displayed in the report are included as pre-rendered images in this folder. This approach was chosen to improve the speed and reliability of PDF rendering. For full reproducibility, the original R Markdown (.Rmd) file is also included, containing the complete code used to generate the analysis and figures.

Data Note: The macroeconomic data used in this project were obtained from the Federal Reserve Economic Data (FRED) repository. Due to data sharing policies, the dataset is not included in this submission. To reproduce the results, please register for an account at https://fred.stlouisfed.org/ and download the required series as specified in the Rmd file.
