# Faculty Investment vs. Student Background on Graduate Earnings

Kellen Sharpe, EBIO 4410, CU Boulder, Fall 2026

Do colleges with better-paid faculty produce higher-earning graduates, or do earnings mostly reflect how wealthy the students already were? I tested this using federal data on 2,585 U.S. four-year colleges.

<img width="1600" height="1200" alt="Figure4" src="https://github.com/user-attachments/assets/7c140462-961b-4ccb-b173-2603f380883d" />


**KEY FINDINGS**
- Faculty salary was the stronger predictor. A one-SD increase in faculty salary (about $28,300) predicted 15.8% higher graduate earnings, almost twice the 8.6% predicted by a one-SD increase in student family income (about $23,200).
- Both effects held after controlling for the other. Each additional $10,000 in faculty salary predicted 5.3% higher earnings (p < 0.001); each additional $10,000 in family income predicted 3.6% (p < 0.001).
- Faculty investment paid off slightly more at lower-income schools. A faculty salary x family income interaction significantly improved the model (likelihood ratio test: χ² = 9.77, df = 1, p = 0.002).
- The fixed effects explained ~46% of the variation in log earnings (~60% with region included).

**DATA**
2019 U.S. Department of Education College Scorecard, provided as a course dataset.
- Response: median earnings of former students 10 years after college entry (log-transformed)
- Predictors: average annual faculty salary; median family income of students
- Random effect: U.S. region (9 regions)

Cleaning: kept four-year, non-online institutions; removed 343 near-duplicate branch campuses of a single college, 13 schools reporting $0 family income, and schools that were missing earnings, salary, or family income data. 

**METHODS**
- Linear mixed-effects models with a random intercept for region (lme4, p-values from lmerTest)
- Interaction model compared to the main model by likelihood ratio test (fit by maximum likelihood, REML = FALSE)
- Assumption checks with performance package; collinearity (VIF), linearity, homogeneity of variance, influential observations, residual normality, and random-effect normality
- Model protocol followed Zuur and Ieno (2016)

**REPRODUCE**
1. Download or clone repository
2. Open `Independent_Project_KRS.Rmd` in RStudio (keep in same folder as CollegeData.csv)
3. Install packages: `install.packages(c("lme4", "lmerTest", "performance", "see", "ggplot2"))`
4. Knit.

**LIMITATIONS**
The data are observational, so faculty salary may stand in for other institutional resources (endowment, class size, selectivity). Earnings are school-level and only include students who received federal aid. 


