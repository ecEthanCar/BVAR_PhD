Ethan A. Carlson - README

All figures displayed in the report are included as pre-rendered images in this folder. 
This approach was chosen to improve the speed and reliability of PDF rendering.

For full reproducibility, the code is split into three R scripts, run in order:
01_data.R (data download and transformation), 02_analysis.R (forecasting and 
sensitivity analysis), and 03_figures.R (figures). The R Markdown file 
(WriteUp.Rmd) renders the report.

Note that the macroeconomic data used in this project were obtained from the 
Federal Reserve Economic Data (FRED) repository. The raw series are not included; 
the transformed series (Y_small_ts.rds) and saved results (rmsfe_comparison.rds, 
lambda_sensitivity.rds) are. To reproduce the results from scratch, please 
register for an account at https://fred.stlouisfed.org/ and download the 
required series as specified in 01_data.R.