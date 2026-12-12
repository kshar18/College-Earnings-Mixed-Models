Independent_Project_KRS
================
2026-12-08

``` r
#packages
install.packages("lme4")
install.packages("lmerTest")
install.packages("performance")
install.packages("see")
install.packages("ggplot2")
```

``` r
#libraries
library(lme4)
library(lmerTest)
library(performance)
library(see)
library(ggplot2)
```

``` r
#clean data
college <- read.csv("Independent_project_KRS.csv")

four <- subset(college, CCSIZSET >= 6 & CCSIZSET <= 17)
four <- subset(four, DISTANCEONLY == 0)
four <- subset(four, REGION != 0)

#how many stevens-henager campuses get removed
sum(substr(four$Name, 1, 15) == "Stevens-Henager")
```

    ## [1] 343

``` r
four <- subset(four, substr(Name, 1, 15) != "Stevens-Henager")
four <- subset(four, !is.na(MD_EARN_WNE_P10))
four <- subset(four, !is.na(AVGFACSAL))
four <- subset(four, !is.na(MD_FAMINC))

#how many schools report $0 fam income
sum(four$MD_FAMINC == 0)
```

    ## [1] 13

``` r
four <- subset(four, MD_FAMINC > 0)

four$REGION <- factor(four$REGION)
four$fac_k    <- four$AVGFACSAL * 12 / 1000  
four$inc_k    <- four$MD_FAMINC / 1000        
four$log_earn <- log(four$MD_EARN_WNE_P10)

nrow(four)
```

    ## [1] 2585

``` r
str(four)
```

    ## 'data.frame':    2585 obs. of  35 variables:
    ##  $ Name           : chr  "Princeton University" "Harvard University" "Yale University" "Columbia University in the City of New York" ...
    ##  $ State          : chr  "NJ" "MA" "CT" "NY" ...
    ##  $ MENONLY        : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ WOMENONLY      : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ ADM_RATE       : num  0.0714 0.0558 0.0673 0.0661 0.0504 ...
    ##  $ SAT_AVG        : int  1490 1497 1498 1473 1479 1506 1507 1450 1457 1544 ...
    ##  $ DISTANCEONLY   : int  0 0 0 0 0 0 0 0 0 0 ...
    ##  $ UGDS           : int  5260 7333 5528 8102 6994 5869 4474 6501 10666 1001 ...
    ##  $ UGDS_WHITE     : num  0.445 0.44 0.465 0.38 0.374 ...
    ##  $ UGDS_BLACK     : num  0.076 0.0644 0.068 0.0764 0.0608 0.0504 0.0568 0.0977 0.0721 0.015 ...
    ##  $ UGDS_HISP      : num  0.093 0.102 0.114 0.132 0.153 ...
    ##  $ UGDS_ASIAN     : num  0.215 0.185 0.173 0.178 0.205 ...
    ##  $ UGDS_AIAN      : num  0.0011 0.0025 0.0062 0.0046 0.0102 0.0024 0.0009 0.0068 0.0009 0.001 ...
    ##  $ UGDS_NHPI      : num  0.0015 0.0005 0.0004 0.001 0.0031 0.0009 0.0002 0.0008 0.0004 0 ...
    ##  $ UGDS_2MOR      : num  0.0384 0.0622 0.0564 0.0499 0.1037 ...
    ##  $ UGDS_NRA       : num  0.1144 0.1107 0.106 0.1501 0.0875 ...
    ##  $ UGDS_UNKN      : num  0.015 0.0325 0.0107 0.0286 0.003 0.0992 0.017 0.0218 0.0292 0.002 ...
    ##  $ COST           : int  59665 62250 63970 66604 62363 67572 61030 63999 64200 60990 ...
    ##  $ TUITIONFEE_IN  : int  43450 45278 47600 53000 46320 51351 46704 49241 49536 45390 ...
    ##  $ TUITIONFEE_OUT : int  43450 45278 47600 53000 46320 51351 46704 49241 49536 45390 ...
    ##  $ UGDS_MEN       : num  0.516 0.525 0.512 0.529 0.524 ...
    ##  $ UGDS_WOMEN     : num  0.483 0.475 0.488 0.471 0.476 ...
    ##  $ Rank           : int  1 2 3 4 4 4 7 8 8 10 ...
    ##  $ AVGFACSAL      : int  16675 20072 16516 17555 21354 17446 16830 15140 16288 18636 ...
    ##  $ PCTFLOAN       : num  0.0451 0.0505 0.1039 0.258 0.1211 ...
    ##  $ GRAD_DEBT_MDN  : num  7500 6500 13500 21500 12475 ...
    ##  $ FIRST_GEN      : num  0.268 0.24 0.253 0.253 0.287 ...
    ##  $ MD_FAMINC      : num  39088 29976 45564 30712 45067 ...
    ##  $ MD_EARN_WNE_P10: int  80500 90900 83200 78200 85700 65500 94200 77900 82400 74200 ...
    ##  $ GT_25K_P10     : num  0.921 0.904 0.894 0.884 0.908 0.858 0.914 0.916 0.907 0.847 ...
    ##  $ REGION         : Factor w/ 9 levels "1","2","3","4",..: 2 1 1 2 8 3 1 5 2 8 ...
    ##  $ CCSIZSET       : int  14 17 17 17 17 17 17 17 16 10 ...
    ##  $ fac_k          : num  200 241 198 211 256 ...
    ##  $ inc_k          : num  39.1 30 45.6 30.7 45.1 ...
    ##  $ log_earn       : num  11.3 11.4 11.3 11.3 11.4 ...

``` r
write.csv(four, "College_clean.csv", row.names = FALSE)
```

``` r
# 2. Data exploration 

#schools per region
table(four$REGION)
```

    ## 
    ##   1   2   3   4   5   6   7   8   9 
    ## 175 389 404 346 641 208  84 292  46

``` r
#summaries of response and predictors
summary(four$MD_EARN_WNE_P10)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   12400   32300   38800   39591   45200  125900

``` r
summary(four$fac_k)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   13.68   63.41   77.96   81.59   97.26  313.01

``` r
summary(four$inc_k)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##    2.40   20.30   36.32   40.21   54.60  119.90

``` r
#median earnings in each region
aggregate(MD_EARN_WNE_P10 ~ REGION, data = four, FUN = median)
```

    ##   REGION MD_EARN_WNE_P10
    ## 1      1           43200
    ## 2      2           45000
    ## 3      3           38800
    ## 4      4           37400
    ## 5      5           36200
    ## 6      6           38800
    ## 7      7           36750
    ## 8      8           38900
    ## 9      9           19100

``` r
#correlation between two predictors
cor(four$fac_k, four$inc_k)
```

    ## [1] 0.5377383

``` r
#highest earnings schools upper tail
head(four[order(-four$MD_EARN_WNE_P10), c("Name", "MD_EARN_WNE_P10")], 10)
```

    ##                                                              Name
    ## 8500                                SUNY Downstate Medical Center
    ## 342                Albany College of Pharmacy and Health Sciences
    ## 4662 Louisiana State University Health Sciences Center-Shreveport
    ## 7942                                 St Louis College of Pharmacy
    ## 5631                                             MCPHS University
    ## 8818                      Thunderbird School of Global Management
    ## 7479                                    Samuel Merritt University
    ## 7                           Massachusetts Institute of Technology
    ## 9396                                   University of the Sciences
    ## 783                                                Babson College
    ##      MD_EARN_WNE_P10
    ## 8500          125900
    ## 342           122600
    ## 4662          122500
    ## 7942          120400
    ## 5631          112700
    ## 8818          111600
    ## 7479          106700
    ## 7              94200
    ## 9396           91800
    ## 783            91400

``` r
#percent of schools missing SAT
mean(is.na(four$SAT_AVG))
```

    ## [1] 0.4924565

``` r
#figure 1 - raw earnings right skew log more normal
par(mfrow = c(1, 2))
hist(four$MD_EARN_WNE_P10, breaks = 40, col = "orchid", border = "darkred",
     main = "Median earnings", xlab = "Earnings 10 yrs after entry (USD)")

hist(four$log_earn, breaks = 40, col = "lightgreen", border = "forestgreen",
     main = "Log median earnings", xlab = "log earnings")
```

![](Independent_Project_KRS_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
par(mfrow = c(1, 1))
```

``` r
#response vs each predictor

par(mfrow = c(1, 2))
plot(log_earn ~ fac_k, data = four, pch = 16, cex = 0.5,
     xlab = "Annual faculty salary ($1000s)",
     ylab = "Log earnings")

plot(log_earn ~ inc_k, data = four, pch = 16, cex = 0.5,
     xlab = "Median family income ($1000s)",
     ylab = "Log earnings")
```

![](Independent_Project_KRS_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
par(mfrow = c(1, 1))
```

``` r
#earnings by region

#figure 2
par(mar = c(8, 7, 2, 1))
boxplot(MD_EARN_WNE_P10 ~ REGION, data = four, log = "y", yaxt = "n", names = c("New England", "Mid East", "Great Lakes", "Plains", "Southeast", "Southwest", "Rocky Mtns", "Far West", "Outlying Areas"), 
        las = 2, xlab = "", 
        ylab = "", col = "lightblue", border = "steelblue")
#dollar labels
axis(2, at = c(20000, 50000, 100000), labels = c("$20,000", "$50,000", "$100,000"), las = 1)
title(ylab = "Median earnings (log scale)", line = 5)
```

![](Independent_Project_KRS_files/figure-gfm/unnamed-chunk-7-1.png)<!-- -->

``` r
par(mar = c(5, 4, 4, 2))
```

``` r
# 3. Main model (H1 and H2)

m1 <- lmer(log_earn ~ fac_k + inc_k + (1 | REGION), data = four)
summary(m1)
```

    ## Linear mixed model fit by REML. t-tests use Satterthwaite's method [
    ## lmerModLmerTest]
    ## Formula: log_earn ~ fac_k + inc_k + (1 | REGION)
    ##    Data: four
    ## 
    ## REML criterion at convergence: -1196.7
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.6276 -0.5453 -0.0311  0.5459  6.9461 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  REGION   (Intercept) 0.01206  0.1098  
    ##  Residual             0.03584  0.1893  
    ## Number of obs: 2585, groups:  REGION, 9
    ## 
    ## Fixed effects:
    ##              Estimate Std. Error        df t value Pr(>|t|)    
    ## (Intercept) 9.947e+00  3.861e-02 8.811e+00  257.62   <2e-16 ***
    ## fac_k       5.202e-03  1.632e-04 2.580e+03   31.88   <2e-16 ***
    ## inc_k       3.543e-03  2.011e-04 2.581e+03   17.62   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##       (Intr) fac_k 
    ## fac_k -0.235       
    ## inc_k -0.031 -0.499

``` r
#remaing variation due to region
0.01206 / (0.01206 + 0.03584)
```

    ## [1] 0.2517745

``` r
#slopes from model
fac_slope <- 0.005202
inc_slope <- 0.003543

#percent change in earnings for every $10k increase
(exp(fac_slope * 10) - 1) * 100
```

    ## [1] 5.339681

``` r
(exp(inc_slope * 10) - 1) * 100
```

    ## [1] 3.606512

``` r
#predictor spread
sd(four$fac_k)
```

    ## [1] 28.26689

``` r
sd(four$inc_k)
```

    ## [1] 23.2044

``` r
#percent change in earnings for a 1 sd increase
(exp(fac_slope * sd(four$fac_k)) - 1) * 100
```

    ## [1] 15.84053

``` r
(exp(inc_slope * sd(four$inc_k)) - 1) * 100
```

    ## [1] 8.568725

``` r
#how much variation model explains 
r2(m1)
```

    ## # R2 for Mixed Models
    ## 
    ##   Conditional R2: 0.599
    ##      Marginal R2: 0.464

``` r
# 4. Model checks
#figure 3
check_model(m1)
```

![](Independent_Project_KRS_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

``` r
#schools with most extreme residuals
four$resid <- resid(m1)
head(four[order(-abs(four$resid)), c("Name", "MD_EARN_WNE_P10", "resid")], 15)
```

    ##                                                               Name
    ## 4662  Louisiana State University Health Sciences Center-Shreveport
    ## 7942                                  St Louis College of Pharmacy
    ## 342                 Albany College of Pharmacy and Health Sciences
    ## 8500                                 SUNY Downstate Medical Center
    ## 5631                                              MCPHS University
    ## 3584                                Helene Fuld College of Nursing
    ## 6762                         Pennsylvania Academy of the Fine Arts
    ## 4744                                     Manhattan School of Music
    ## 10009                         Yeshiva Gedolah Imrei Yosef D'spinka
    ## 7479                                     Samuel Merritt University
    ## 7048                  Rabbinical College Bobover Yeshiva Bnei Zion
    ## 8805                                   Thomas Jefferson University
    ## 1534                                          Career Point College
    ## 1543                                          Career Point College
    ## 1552                                          Career Point College
    ##       MD_EARN_WNE_P10      resid
    ## 4662           122500  1.3150202
    ## 7942           120400  0.9589018
    ## 342            122600  0.9544456
    ## 8500           125900  0.9474534
    ## 5631           112700  0.9335243
    ## 3584            85600  0.8942864
    ## 6762            15200 -0.8760929
    ## 4744            21300 -0.8661229
    ## 10009           13100 -0.8262634
    ## 7479           106700  0.7897083
    ## 7048            13400 -0.7574782
    ## 8805            87400  0.7528404
    ## 1534            20500 -0.7513484
    ## 1543            20500 -0.7513484
    ## 1552            20500 -0.7513484

``` r
# check collinearity, normality, singularity

check_collinearity(m1)
```

    ## # Check for Multicollinearity
    ## 
    ## Low Correlation
    ## 
    ##   Term  VIF   VIF 95% CI adj. VIF Tolerance Tolerance 95% CI
    ##  fac_k 1.33 [1.27, 1.40]     1.15      0.75     [0.71, 0.79]
    ##  inc_k 1.33 [1.27, 1.40]     1.15      0.75     [0.71, 0.79]

``` r
check_normality(m1)
```

    ## Warning: Non-normality of residuals detected (p < .001).

``` r
check_singularity(m1)
```

    ## [1] FALSE

``` r
# 5. Interaction Model

#Fit both models with REML false
m1_ml <- lmer(log_earn ~ fac_k + inc_k + (1 | REGION), data = four, REML = FALSE)

m2_ml <- lmer(log_earn ~ fac_k * inc_k + (1 | REGION), data = four, REML = FALSE)

#test whether adding interaction makes the model better
anova(m1_ml, m2_ml)
```

    ## Data: four
    ## Models:
    ## m1_ml: log_earn ~ fac_k + inc_k + (1 | REGION)
    ## m2_ml: log_earn ~ fac_k * inc_k + (1 | REGION)
    ##       npar     AIC     BIC logLik -2*log(L)  Chisq Df Pr(>Chisq)   
    ## m1_ml    5 -1222.6 -1193.3 616.32   -1232.6                        
    ## m2_ml    6 -1230.4 -1195.3 621.21   -1242.4 9.7725  1   0.001771 **
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

``` r
summary(m2_ml)
```

    ## Linear mixed model fit by maximum likelihood . t-tests use Satterthwaite's
    ##   method [lmerModLmerTest]
    ## Formula: log_earn ~ fac_k * inc_k + (1 | REGION)
    ##    Data: four
    ## 
    ##       AIC       BIC    logLik -2*log(L)  df.resid 
    ##   -1230.4   -1195.3     621.2   -1242.4      2579 
    ## 
    ## Scaled residuals: 
    ##     Min      1Q  Median      3Q     Max 
    ## -4.6755 -0.5553 -0.0409  0.5341  6.9672 
    ## 
    ## Random effects:
    ##  Groups   Name        Variance Std.Dev.
    ##  REGION   (Intercept) 0.009114 0.09547 
    ##  Residual             0.035697 0.18894 
    ## Number of obs: 2585, groups:  REGION, 9
    ## 
    ## Fixed effects:
    ##               Estimate Std. Error         df t value Pr(>|t|)    
    ## (Intercept)  9.890e+00  3.866e-02  1.661e+01 255.837  < 2e-16 ***
    ## fac_k        5.914e-03  2.777e-04  2.581e+03  21.294  < 2e-16 ***
    ## inc_k        5.239e-03  5.747e-04  2.582e+03   9.115  < 2e-16 ***
    ## fac_k:inc_k -1.828e-05  5.818e-06  2.584e+03  -3.143  0.00169 ** 
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Correlation of Fixed Effects:
    ##             (Intr) fac_k  inc_k 
    ## fac_k       -0.519              
    ## inc_k       -0.452  0.657       
    ## fac_k:inc_k  0.471 -0.810 -0.937
    ## fit warnings:
    ## Some predictor variables are on very different scales: consider rescaling. 
    ## You may also use (g)lmerControl(autoscale = TRUE) to improve numerical stability.

``` r
#faculty salary effect at low vs high income
fac_slope2 <- 0.005914
int_slope <- -0.00001828

quantile(four$inc_k, c(0.25, 0.75))
```

    ##     25%     75% 
    ## 20.2955 54.5980

``` r
(exp((fac_slope2 + int_slope * 20.2955) * 10) - 1) * 100
```

    ## [1] 5.699501

``` r
(exp((fac_slope2 + int_slope * 54.5980) * 10) - 1) * 100
```

    ## [1] 5.038786

``` r
# Figure 4. interaction model diagnostics
check_model(m2_ml)
```

![](Independent_Project_KRS_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
check_normality(m2_ml)
```

    ## Warning: Non-normality of residuals detected (p < .001).

``` r
# 6. CU Boulder

#find CU
boulder <- subset(four, Name == "University of Colorado Boulder")

#CU actual earnings
boulder$MD_EARN_WNE_P10
```

    ## [1] 48100

``` r
#CU predicted earnings from the model
exp(predict(m1, newdata = boulder))
```

    ##     9193 
    ## 52315.39

``` r
#CU gap between actual and predicted earnings log scale
cu_gap <- log(48100) - log(52315)
cu_gap
```

    ## [1] -0.08400096

``` r
#$1000s of faculty salary gap is equal to
cu_gap / 0.005202
```

    ## [1] -16.14782

``` r
boulder$fac_k
```

    ## [1] 128.244

``` r
boulder$inc_k
```

    ## [1] 65.501

``` r
boulder$REGION
```

    ## [1] 7
    ## Levels: 1 2 3 4 5 6 7 8 9

``` r
# 7. Other Figures

#model predictions at median fam income
pred <- data.frame(fac_k = 14:313, inc_k = median(four$inc_k))
pred$earn <- exp(predict(m1, newdata = pred, re.form = NA))

#Figure 5
ggplot(four, aes(x = fac_k, y = MD_EARN_WNE_P10, color = inc_k)) +
  geom_point(alpha = 0.6, size = 1) +
  geom_smooth(method = "lm", color = "black") +
  scale_y_log10(labels = scales::dollar) + 
  scale_color_viridis_c(name = "Family income\n($1000s)") +
  xlab("Average annual faculty salary ($1000s)") + 
  ylab("Median earnings 10 years after entry (log scale)") + 
  geom_line(data = pred, aes(x = fac_k, y = earn), color = "red", 
  linewidth = 1, inherit.aes = FALSE) + 
  theme_classic()
```

![](Independent_Project_KRS_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->
