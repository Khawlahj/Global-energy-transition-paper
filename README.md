# Global Energy Transition and GCC Equities During Periods of Heightened Uncertainty and Geopolitical Risks

This repository contains the data, code and results for the paper by Khawlah A. Aljunidel, Kausik Chaudhuri and Ali Raza.

Contact: Khawlah A. Aljunidel (Kaaljunidel@pnu.edu.sa)

# About the paper

The paper studies how oil prices, clean energy, CO2 emission prices and geopolitical risk are connected with the six GCC stock markets. It uses three methods:

- Barunik and Ellington (2024): transitory and persistent connectedness (MATLAB)
- Chatziantoniou et al. (2021): short-run and long-run frequency connectedness (R)
- Antonakakis et al. (2020): TVP-VAR connectedness of GARCH volatility (R)

# Data

The data are daily returns from 6 January 2016 to 12 September 2023. The variables are:

- S&P Global Clean Energy Index
- Crude oil price
- CO2 emission allowance price
- Geopolitical Risk Index (GPR)
- The stock indices of Saudi Arabia, UAE, Kuwait, Qatar, Oman and Bahrain

The data come from Bloomberg, Refinitiv, S&P Dow Jones Indices and the GPR website of Caldara and Iacoviello. Because the original prices are licensed, only the returns are shared here.

The two crisis periods are COVID-19 (11 March 2020 to 18 February 2022) and the Russia-Ukraine war (from 24 February 2022).

# Folders

The repository has four folders, one for the data and one for each method:

- `Data` – the return series (`countrydataGPR.xlsx`, `returns1.xlsx`), the R data files, the GARCH volatilities (`GARCH.Rds`) and the main R code (`EE codes.R`)
- `Barunik and Ellington 2024` – the MATLAB code in `functions` and the network plots and tables in `plots`
- `Chatziantoniou et al 2021` – the tables and figures for the frequency connectedness; sub-sample results are in `Results3` and GARCH results in `Results3/Garch`
- `Antonakakis et al 2021` – the main results in `Main results`, the GARCH code and results in `GARCH`, and the robustness checks with 5, 10, 15 and 20-day moving averages in `Volatility Moving Average`

# How to run the code

1. Install R and these packages: ConnectednessApproach, rugarch, zoo, dplyr, readxl, writexl.
2. Load the data in R from the `Data` folder.
3. Run `Data/EE codes.R` for the connectedness results, and `Antonakakis et al 2021/GARCH/GARCHcodes.R` for the GARCH volatility. Change the save paths in the scripts to a folder on your computer.
4. For the Barunik and Ellington results, open MATLAB, go to `Barunik and Ellington 2024/functions` and run `Dynamic_Nets_Master.m`.

# Citation

If you use these files, please cite the paper.
