\# Income Inequality Analysis (1980–2025)



\## Overview



This project analyzes income inequality across five countries between 1980 and 2025 using data from the World Inequality Database (WID).



The analysis explores income distribution, inequality indicators, and changes over time through statistical analysis and data visualization using R.



\## Countries



\- France

\- Germany

\- Morocco

\- Spain

\- United States



\## Objectives



\- Analyze changes in income distribution over time.

\- Compare income inequality across five countries.

\- Study the evolution of the Top 10% and Bottom 50% income shares.

\- Visualize income distribution using Lorenz curves.

\- Estimate and compare Gini coefficients.



\## Data Source



The primary data source is the \[World Inequality Database (WID)](https://wid.world/).



\## Methodology



The project includes:



\- Income shares by decile.

\- Top 10% and Bottom 50% income shares.

\- Lorenz curves.

\- Gini coefficient estimation.

\- Cross-country comparisons over time.



\*\*Note:\*\* Gini coefficients estimated from decile-level data are approximations and should not be interpreted as official WID Gini indicators.



\## Technologies



\- R

\- Statistical Analysis

\- Data Cleaning and Processing

\- Data Visualization

\- CSV datasets



\## Repository Structure



```text

income-inequality-analysis/

├── projet\_inegalites\_revenus.R

├── data/

│   ├── gini\_by\_country\_year.csv

│   ├── income\_quality\_clean.csv

│   ├── income\_shares\_clean.csv

│   └── income\_shares\_clean\_rebuilt.csv

├── presentation/

│   └── Presentation\_Inégalités\_Revenus.pptx

└── README.md

```



\## How to Run



1\. Clone or download this repository.

2\. Open the project in RStudio.

3\. Install the required R packages.

4\. Run `projet\_inegalites\_revenus.R`.



Ensure that the data files are available at the paths expected by the R script.



\## Presentation



The PowerPoint presentation is available in the `presentation/` directory.



\## Author



\*\*Mohamed Amine EL ABBAR\*\*



DUT – Decision-Making Computing and Statistics (IDS)  

École Supérieure de Technologie, Fkih Ben Salah



\## Purpose



Academic project developed for educational and analytical purposes.

