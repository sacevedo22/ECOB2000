    library(ggplot2)
    library(tidyverse)

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.6
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ lubridate 1.9.4     ✔ tibble    3.3.1
    ## ✔ purrr     1.2.1     ✔ tidyr     1.3.2
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

    library(haven)
    library(lmtest)

    ## Loading required package: zoo
    ## 
    ## Attaching package: 'zoo'
    ## 
    ## The following objects are masked from 'package:base':
    ## 
    ##     as.Date, as.Date.numeric

    library(sandwich)
    library(dplyr)
    library(car)

    ## Loading required package: carData
    ## 
    ## Attaching package: 'car'
    ## 
    ## The following object is masked from 'package:dplyr':
    ## 
    ##     recode
    ## 
    ## The following object is masked from 'package:purrr':
    ## 
    ##     some

    load("ACS2021_couples.RData")

## Here we create useful labels in the `RACE` and `h_race` data.

    acs2021_couples$RACE <- fct_recode(as.factor(acs2021_couples$RACE),
                                          "White" = "1",
                                          "Black" = "2",
                                          "American Indian or Alaska Native" = "3",
                                          "Chinese" = "4",
                                          "Japanese" = "5",
                                          "Other Asian or Pacific Islander" = "6",
                                          "Other race" = "7",
                                          "two races" = "8",
                                          "three races" = "9")
                                          
    acs2021_couples$h_race <- fct_recode(as.factor(acs2021_couples$h_race),
                                       "White" = "1",
                                       "Black" = "2",
                                       "American Indian or Alaska Native" = "3",
                                       "Chinese" = "4",
                                       "Japanese" = "5",
                                       "Other Asian or Pacific Islander" = "6",
                                       "Other race" = "7",
                                       "two races" = "8",
                                       "three races" = "9")

    acs2021_couples$HISPAN <- fct_recode(as.factor(acs2021_couples$HISPAN),
                                         "Not Hispanic" = "0",
                                         "Mexican" = "1",
                                         "Puerto Rican" = "2",
                                         "Cuban" = "3",
                                         "Other" = "4")
    acs2021_couples$h_hispan <- fct_recode(as.factor(acs2021_couples$h_hispan),
                                         "Not Hispanic" = "0",
                                         "Mexican" = "1",
                                         "Puerto Rican" = "2",
                                         "Cuban" = "3",
                                         "Other" = "4")

    table(acs2021_couples$RACE, useNA = "ifany")

    ## 
    ##                            White                            Black 
    ##                           560377                            45444 
    ## American Indian or Alaska Native                          Chinese 
    ##                             7306                            13010 
    ##                         Japanese  Other Asian or Pacific Islander 
    ##                             2806                            37877 
    ##                       Other race                        two races 
    ##                            40061                            65624 
    ##                      three races 
    ##                             3559

    table(acs2021_couples$h_race, useNA = "ifany")

    ## 
    ##                            White                            Black 
    ##                           576745                            42413 
    ## American Indian or Alaska Native                          Chinese 
    ##                             6965                            12293 
    ##                         Japanese  Other Asian or Pacific Islander 
    ##                             2047                            33465 
    ##                       Other race                        two races 
    ##                            34399                            63773 
    ##                      three races 
    ##                             3964

    table(acs2021_couples$HISPAN, useNA = "ifany")

    ## 
    ## Not Hispanic      Mexican Puerto Rican        Cuban        Other 
    ##       676801        58441         8292         4591        27939

    table(acs2021_couples$h_hispan, useNA = "ifany")

    ## 
    ## Not Hispanic      Mexican Puerto Rican        Cuban        Other 
    ##       683997        53591         7954         4564        25958

## Here is the recreation of the simple measure of years of education we did in a previous lab. This makes it easier to work with `EDUC` and `h_educ` data.

    acs2021_couples$educ_numeric <- fct_recode(acs2021_couples$EDUC,
                                               "0" = "N/A or no schooling",
                                               "2" = "Nursery school to grade 4",
                                               "6.5" = "Grade 5, 6, 7, or 8",
                                               "9" = "Grade 9",
                                               "10" = "Grade 10",
                                               "11" = "Grade 11",
                                               "12" = "Grade 12",
                                               "13" = "1 year of college",
                                               "14" = "2 years of college",
                                               "15" = "4 years of college",
                                               "16" = "5+ years of college")

    acs2021_couples$educ_numeric <- droplevels(acs2021_couples$educ_numeric)

    acs2021_couples$educ_numeric <- as.numeric(levels(acs2021_couples$educ_numeric))[acs2021_couples$educ_numeric]

    acs2021_couples$h_educ_numeric <- fct_recode(acs2021_couples$h_educ,
                                               "0" = "N/A or no schooling",
                                               "2" = "Nursery school to grade 4",
                                               "6.5" = "Grade 5, 6, 7, or 8",
                                               "9" = "Grade 9",
                                               "10" = "Grade 10",
                                               "11" = "Grade 11",
                                               "12" = "Grade 12",
                                               "13" = "1 year of college",
                                               "14" = "2 years of college",
                                               "15" = "4 years of college",
                                               "16" = "5+ years of college")

    acs2021_couples$h_educ_numeric <- droplevels(acs2021_couples$h_educ_numeric)

    acs2021_couples$h_educ_numeric <- as.numeric(levels(acs2021_couples$h_educ_numeric))[acs2021_couples$h_educ_numeric]

    acs2021_couples$educ_diff <- acs2021_couples$educ_numeric - acs2021_couples$h_educ_numeric

    table(acs2021_couples$educ_numeric, useNA = "ifany")

    ## 
    ##      0      2    6.5      9     10     11     12     13     14     15     16 
    ##  13407   3435  14381   7069   8796   9860 275597  94145  68581 170194 110599

    table(acs2021_couples$h_educ_numeric, useNA = "ifany")

    ## 
    ##      0      2    6.5      9     10     11     12     13     14     15     16 
    ##   9827   2400  11206   5576   6039   7034 225207  99724  72438 192745 143868

## Here we fix the labeling of `h_sex` so that we can easily work with the data.

    acs2021_couples$h_sex <- fct_recode(as.factor(acs2021_couples$h_sex), 
                                                    "Male"="1",
                                                    "Female"="2")

## Here we create `age_diff` as we did in the prervious lab.

    acs2021_couples$age_diff <- acs2021_couples$AGE - acs2021_couples$h_age

## Dummy variable created for if the man is more than 4 years older than the woman and he is the head of the house.

    trad_data <- acs2021_couples %>% filter( (SEX == "Female") & (h_sex == "Male") )

    trad_data$he_more_than_4yrs_than_her <- as.numeric(trad_data$age_diff < -4)

    table(trad_data$he_more_than_4yrs_than_her,cut(trad_data$age_diff,c(-100,-10, -5, 0, 5, 10, 100)))

    ##    
    ##     (-100,-10] (-10,-5] (-5,0]  (0,5] (5,10] (10,100]
    ##   0          0        0 223527  69982  11563     3773
    ##   1      32839    70591      0      0      0        0

## The first two regressions that are run, will be including age and education variables. Our dependent variable, or *y*, here is `he_more_than_4yrs_than_her`.

    ols_out1 <- lm(he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + AGE, data = trad_data)
    summary(ols_out1)

    ## 
    ## Call:
    ## lm(formula = he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + 
    ##     AGE, data = trad_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -0.5080 -0.2625 -0.2263  0.5364  0.8674 
    ## 
    ## Coefficients:
    ##                  Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)     5.476e-01  4.588e-03  119.37   <2e-16 ***
    ## educ_numeric   -9.827e-03  3.046e-04  -32.26   <2e-16 ***
    ## h_educ_numeric -3.714e-03  3.089e-04  -12.02   <2e-16 ***
    ## AGE            -2.204e-03  4.136e-05  -53.30   <2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.431 on 412271 degrees of freedom
    ## Multiple R-squared:  0.01157,    Adjusted R-squared:  0.01156 
    ## F-statistic:  1608 on 3 and 412271 DF,  p-value: < 2.2e-16

    ols_out2 <- lm(he_more_than_4yrs_than_her ~ EDUC + h_educ + AGE, data = trad_data)
    summary(ols_out2)

    ## 
    ## Call:
    ## lm(formula = he_more_than_4yrs_than_her ~ EDUC + h_educ + AGE, 
    ##     data = trad_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -0.5033 -0.2640 -0.2258  0.5672  0.8989 
    ## 
    ## Coefficients:
    ##                                   Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                      5.059e-01  6.615e-03  76.479  < 2e-16 ***
    ## EDUCNursery school to grade 4    1.861e-02  1.190e-02   1.563  0.11797    
    ## EDUCGrade 5, 6, 7, or 8         -3.023e-02  7.739e-03  -3.907 9.35e-05 ***
    ## EDUCGrade 9                     -2.995e-02  9.542e-03  -3.139  0.00170 ** 
    ## EDUCGrade 10                    -1.098e-02  8.890e-03  -1.236  0.21664    
    ## EDUCGrade 11                    -2.123e-02  8.666e-03  -2.449  0.01431 *  
    ## EDUCGrade 12                    -5.010e-02  5.812e-03  -8.621  < 2e-16 ***
    ## EDUC1 year of college           -6.841e-02  6.070e-03 -11.270  < 2e-16 ***
    ## EDUC2 years of college          -7.309e-02  6.135e-03 -11.914  < 2e-16 ***
    ## EDUC4 years of college          -1.049e-01  5.955e-03 -17.621  < 2e-16 ***
    ## EDUC5+ years of college         -1.187e-01  6.076e-03 -19.537  < 2e-16 ***
    ## h_educNursery school to grade 4  2.589e-02  1.299e-02   1.993  0.04630 *  
    ## h_educGrade 5, 6, 7, or 8       -1.708e-02  8.049e-03  -2.122  0.03386 *  
    ## h_educGrade 9                   -4.084e-02  9.648e-03  -4.233 2.31e-05 ***
    ## h_educGrade 10                  -2.599e-02  9.468e-03  -2.745  0.00604 ** 
    ## h_educGrade 11                  -3.630e-02  9.152e-03  -3.966 7.31e-05 ***
    ## h_educGrade 12                  -5.559e-02  6.149e-03  -9.041  < 2e-16 ***
    ## h_educ1 year of college         -4.889e-02  6.357e-03  -7.691 1.47e-14 ***
    ## h_educ2 years of college        -5.917e-02  6.499e-03  -9.104  < 2e-16 ***
    ## h_educ4 years of college        -7.391e-02  6.261e-03 -11.805  < 2e-16 ***
    ## h_educ5+ years of college       -4.201e-02  6.343e-03  -6.624 3.51e-11 ***
    ## AGE                             -2.357e-03  4.189e-05 -56.267  < 2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.4307 on 412253 degrees of freedom
    ## Multiple R-squared:  0.01323,    Adjusted R-squared:  0.01318 
    ## F-statistic: 263.3 on 21 and 412253 DF,  p-value: < 2.2e-16

    coeftest(ols_out1, vcov = vcovHC)

    ## 
    ## t test of coefficients:
    ## 
    ##                   Estimate  Std. Error t value  Pr(>|t|)    
    ## (Intercept)     5.4763e-01  4.8355e-03 113.254 < 2.2e-16 ***
    ## educ_numeric   -9.8265e-03  3.2822e-04 -29.939 < 2.2e-16 ***
    ## h_educ_numeric -3.7140e-03  3.3520e-04 -11.080 < 2.2e-16 ***
    ## AGE            -2.2044e-03  3.9425e-05 -55.914 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    coeftest(ols_out2, vcov = vcovHC)

    ## 
    ## t test of coefficients:
    ## 
    ##                                    Estimate  Std. Error  t value  Pr(>|t|)    
    ## (Intercept)                      5.0591e-01  7.2061e-03  70.2051 < 2.2e-16 ***
    ## EDUCNursery school to grade 4    1.8612e-02  1.3173e-02   1.4128 0.1577109    
    ## EDUCGrade 5, 6, 7, or 8         -3.0235e-02  8.4880e-03  -3.5621 0.0003680 ***
    ## EDUCGrade 9                     -2.9949e-02  1.0311e-02  -2.9047 0.0036767 ** 
    ## EDUCGrade 10                    -1.0984e-02  9.6287e-03  -1.1408 0.2539595    
    ## EDUCGrade 11                    -2.1227e-02  9.3356e-03  -2.2738 0.0229805 *  
    ## EDUCGrade 12                    -5.0101e-02  6.3967e-03  -7.8323 4.801e-15 ***
    ## EDUC1 year of college           -6.8407e-02  6.6413e-03 -10.3001 < 2.2e-16 ***
    ## EDUC2 years of college          -7.3086e-02  6.6976e-03 -10.9123 < 2.2e-16 ***
    ## EDUC4 years of college          -1.0493e-01  6.5317e-03 -16.0643 < 2.2e-16 ***
    ## EDUC5+ years of college         -1.1870e-01  6.6343e-03 -17.8925 < 2.2e-16 ***
    ## h_educNursery school to grade 4  2.5889e-02  1.4626e-02   1.7700 0.0767196 .  
    ## h_educGrade 5, 6, 7, or 8       -1.7077e-02  8.9124e-03  -1.9161 0.0553476 .  
    ## h_educGrade 9                   -4.0836e-02  1.0407e-02  -3.9240 8.711e-05 ***
    ## h_educGrade 10                  -2.5993e-02  1.0266e-02  -2.5319 0.0113464 *  
    ## h_educGrade 11                  -3.6299e-02  9.8845e-03  -3.6723 0.0002404 ***
    ## h_educGrade 12                  -5.5594e-02  6.8201e-03  -8.1515 3.604e-16 ***
    ## h_educ1 year of college         -4.8893e-02  7.0197e-03  -6.9651 3.287e-12 ***
    ## h_educ2 years of college        -5.9168e-02  7.1401e-03  -8.2867 < 2.2e-16 ***
    ## h_educ4 years of college        -7.3913e-02  6.9233e-03 -10.6760 < 2.2e-16 ***
    ## h_educ5+ years of college       -4.2014e-02  7.0061e-03  -5.9967 2.015e-09 ***
    ## AGE                             -2.3572e-03  4.0167e-05 -58.6839 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    library(modelsummary)

    modelsummary(
      list(
        "model 1" = ols_out1,
        "model 2" = ols_out2
      ),
      vcov = "HC1",
      statistic = "({std.error})",
      stars = TRUE,
      title = "Regression Results: Educational Attainment"
    )

<table style="width:86%;">
<caption>Regression Results: Educational Attainment</caption>
<colgroup>
<col style="width: 47%" />
<col style="width: 19%" />
<col style="width: 19%" />
</colgroup>
<thead>
<tr>
<th></th>
<th>model 1</th>
<th>model 2</th>
</tr>
</thead>
<tbody>
<tr>
<td>(Intercept)</td>
<td>0.548***</td>
<td>0.506***</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
<td>(0.007)</td>
</tr>
<tr>
<td>educ_numeric</td>
<td>-0.010***</td>
<td></td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
<td></td>
</tr>
<tr>
<td>h_educ_numeric</td>
<td>-0.004***</td>
<td></td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
<td></td>
</tr>
<tr>
<td>AGE</td>
<td>-0.002***</td>
<td>-0.002***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
<td>(0.000)</td>
</tr>
<tr>
<td>EDUCNursery school to grade 4</td>
<td></td>
<td>0.019</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.013)</td>
</tr>
<tr>
<td>EDUCGrade 5, 6, 7, or 8</td>
<td></td>
<td>-0.030***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.008)</td>
</tr>
<tr>
<td>EDUCGrade 9</td>
<td></td>
<td>-0.030**</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.010)</td>
</tr>
<tr>
<td>EDUCGrade 10</td>
<td></td>
<td>-0.011</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.010)</td>
</tr>
<tr>
<td>EDUCGrade 11</td>
<td></td>
<td>-0.021*</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.009)</td>
</tr>
<tr>
<td>EDUCGrade 12</td>
<td></td>
<td>-0.050***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.006)</td>
</tr>
<tr>
<td>EDUC1 year of college</td>
<td></td>
<td>-0.068***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>EDUC2 years of college</td>
<td></td>
<td>-0.073***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>EDUC4 years of college</td>
<td></td>
<td>-0.105***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>EDUC5+ years of college</td>
<td></td>
<td>-0.119***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>h_educNursery school to grade 4</td>
<td></td>
<td>0.026+</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.015)</td>
</tr>
<tr>
<td>h_educGrade 5, 6, 7, or 8</td>
<td></td>
<td>-0.017+</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.009)</td>
</tr>
<tr>
<td>h_educGrade 9</td>
<td></td>
<td>-0.041***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.010)</td>
</tr>
<tr>
<td>h_educGrade 10</td>
<td></td>
<td>-0.026*</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.010)</td>
</tr>
<tr>
<td>h_educGrade 11</td>
<td></td>
<td>-0.036***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.010)</td>
</tr>
<tr>
<td>h_educGrade 12</td>
<td></td>
<td>-0.056***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>h_educ1 year of college</td>
<td></td>
<td>-0.049***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>h_educ2 years of college</td>
<td></td>
<td>-0.059***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>h_educ4 years of college</td>
<td></td>
<td>-0.074***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>h_educ5+ years of college</td>
<td></td>
<td>-0.042***</td>
</tr>
<tr>
<td></td>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>Num.Obs.</td>
<td>412275</td>
<td>412275</td>
</tr>
<tr>
<td>R2</td>
<td>0.012</td>
<td>0.013</td>
</tr>
<tr>
<td>R2 Adj.</td>
<td>0.012</td>
<td>0.013</td>
</tr>
<tr>
<td>AIC</td>
<td>476020.4</td>
<td>475361.0</td>
</tr>
<tr>
<td>BIC</td>
<td>476075.1</td>
<td>475612.4</td>
</tr>
<tr>
<td>Log.Lik.</td>
<td>-238005.223</td>
<td>-237657.518</td>
</tr>
<tr>
<td>F</td>
<td>1582.012</td>
<td>261.610</td>
</tr>
<tr>
<td>RMSE</td>
<td>0.43</td>
<td>0.43</td>
</tr>
<tr>
<td>Std.Errors</td>
<td>HC1</td>
<td>HC1</td>
</tr>
</tbody><tfoot>
<tr>
<td colspan="3"><ul>
<li>p &lt; 0.1, * p &lt; 0.05, ** p &lt; 0.01, *** p &lt; 0.001</li>
</ul></td>
</tr>
</tfoot>
&#10;</table>

## Here are some intersting graphs that visualize our regression results.

    # Extract robust regression results
    edu_results <- coeftest(
      ols_out2,
      vcov = vcovHC(ols_out2, type = "HC1")
    )

    edu_results <- data.frame(
      term = rownames(edu_results),
      estimate = edu_results[, 1],
      std.error = edu_results[, 2]
    )

    # Calculate 95% confidence intervals
    edu_results <- edu_results %>%
      mutate(
        conf.low = estimate - 1.96 * std.error,
        conf.high = estimate + 1.96 * std.error
      ) %>%
      filter(grepl("^EDUC|^h_educ", term))

    # Create graph
    ggplot(edu_results, aes(x = estimate, y = reorder(term, estimate))) +
      geom_point(color = "steelblue", size = 2) +
      geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                     height = 0.2) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      labs(
        title = "Education and Spousal Age Differences",
        x = "Estimated coefficient",
        y = "Education category"
      ) +
      theme_minimal()

    ## Warning: `geom_errorbarh()` was deprecated in ggplot2 4.0.0.
    ## ℹ Please use the `orientation` argument of `geom_errorbar()` instead.
    ## This warning is displayed once per session.
    ## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
    ## generated.

    ## `height` was translated to `width`.

![](hw8_files/figure-markdown_strict/unnamed-chunk-14-1.png)

    ggplot(trad_data, aes(x = educ_numeric,
                          y = he_more_than_4yrs_than_her)) +
      stat_summary(
        fun = mean,
        geom = "point",
        color = "steelblue",
        size = 3
      ) +
      stat_summary(
        fun = mean,
        geom = "line",
        aes(group = 1),
        color = "red"
      ) +
      labs(
        title = "Education and Spousal Age Differences",
        x = "Wife's Years of Education",
        y = "Proportion with Husband More Than 4 Years Older"
      ) +
      theme_minimal()

![](hw8_files/figure-markdown_strict/unnamed-chunk-15-1.png)

    ggplot(trad_data, aes(x = EDUC,
                          y = he_more_than_4yrs_than_her)) +
      stat_summary(fun = mean, geom = "bar", fill = "darkgreen") +
      labs(
        title = "Spousal Age Differences by Wife's Education",
        x = "Wife's Education",
        y = "Proportion with Husband More Than 4 Years Older"
      ) +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))

![](hw8_files/figure-markdown_strict/unnamed-chunk-16-1.png)

## Model 1: Education and Age Differences Between Spouses

- This regression examines the relationship between both spouses’
  educational attainment and the likelihood that the husband is more
  than four years older than his wife in traditional couples. The
  results show that both spouses’ education levels are negatively and
  statistically significantly associated with this likelihood (p less
  than 0.001).

- Specifically, a one-unit increase in the wife’s education score is
  associated with a 0.98 percentage-point decrease in the probability of
  having a husband more than four years older, while a one-unit increase
  in the husband’s education score is associated with a 0.37
  percentage-point decrease, holding other variables constant. The
  wife’s current age is also negatively associated with the outcome,
  with each additional year corresponding to a 0.22 percentage-point
  decrease in this probability. Overall, the model is statistically
  significant (p less than 0.001), although its R-squared of 0.01157
  indicates that it explains approximately 1.16% of the variation in the
  outcome.

## Model 2: Categorical Education and Spousal Age Differences

- This regression examines the relationship between spouses’ educational
  attainment and the likelihood that the husband is more than four years
  older than his wife in traditional relationships. The results show
  that higher education levels are generally negatively associated with
  this likelihood for both spouses, compared with the reference category
  of no schooling.

- For example, wives with four or more years of college have
  approximately 10.5–11.9 percentage-point lower probabilities of having
  a substantially older husband. The wife’s current age is also
  negatively associated with the outcome, with each additional year
  corresponding to a 0.24 percentage-point decrease in this probability.
  The model is statistically significant (p less than 0.001), but its
  R-squared of 0.01323 indicates that it explains only 1.32% of the
  variation in the outcome.

## Joint Hypothesis Tests

    linearHypothesis(
      ols_out2,
      c(
        "EDUCNursery school to grade 4 = 0",
        "EDUCGrade 5, 6, 7, or 8 = 0",
        "EDUCGrade 9 = 0",
        "EDUCGrade 10 = 0",
        "EDUCGrade 11 = 0",
        "EDUCGrade 12 = 0",
        "EDUC1 year of college = 0",
        "EDUC2 years of college = 0",
        "EDUC4 years of college = 0",
        "EDUC5+ years of college = 0"
      ),
      vcov. = vcovHC(ols_out2, type = "HC1")
    )

    ## 
    ## Linear hypothesis test:
    ## EDUCNursery school to grade 4 = 0
    ## EDUCGrade 5, 6, 7, or 8 = 0
    ## EDUCGrade 9 = 0
    ## EDUCGrade 10 = 0
    ## EDUCGrade 11 = 0
    ## EDUCGrade 12 = 0
    ## EDUC1 year of college = 0
    ## EDUC2 years of college = 0
    ## EDUC4 years of college = 0
    ## EDUC5+ years of college = 0
    ## 
    ## Model 1: restricted model
    ## Model 2: he_more_than_4yrs_than_her ~ EDUC + h_educ + AGE
    ## 
    ## Note: Coefficient covariance matrix supplied.
    ## 
    ##   Res.Df Df      F    Pr(>F)    
    ## 1 412263                        
    ## 2 412253 10 131.51 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    linearHypothesis(
      ols_out2,
      c(
        "h_educNursery school to grade 4 = 0",
        "h_educGrade 5, 6, 7, or 8 = 0",
        "h_educGrade 9 = 0",
        "h_educGrade 10 = 0",
        "h_educGrade 11 = 0",
        "h_educGrade 12 = 0",
        "h_educ1 year of college = 0",
        "h_educ2 years of college = 0",
        "h_educ4 years of college = 0",
        "h_educ5+ years of college = 0"
      ),
      vcov. = vcovHC(ols_out2, type = "HC1")
    )

    ## 
    ## Linear hypothesis test:
    ## h_educNursery school to grade 4 = 0
    ## h_educGrade 5, 6, 7, or 8 = 0
    ## h_educGrade 9 = 0
    ## h_educGrade 10 = 0
    ## h_educGrade 11 = 0
    ## h_educGrade 12 = 0
    ## h_educ1 year of college = 0
    ## h_educ2 years of college = 0
    ## h_educ4 years of college = 0
    ## h_educ5+ years of college = 0
    ## 
    ## Model 1: restricted model
    ## Model 2: he_more_than_4yrs_than_her ~ EDUC + h_educ + AGE
    ## 
    ## Note: Coefficient covariance matrix supplied.
    ## 
    ##   Res.Df Df      F    Pr(>F)    
    ## 1 412263                        
    ## 2 412253 10 42.638 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

- The joint hypothesis test for the wife’s education is highly
  statistically significant (F = 131.51, p&lt; 0.001). Therefore, we
  reject the null hypothesis that all of the wife’s education
  coefficients are jointly equal to zero. This indicates that the wife’s
  educational attainment, considered as a whole, is significantly
  associated with the likelihood of her husband being more than four
  years older, controlling for the husband’s education and the wife’s
  age. At least one education category differs significantly from the
  reference category.

- Similarly, the joint hypothesis test for the husband’s education is
  also highly statistically significant (F = 42.638, p less than 0.001).
  Therefore, we also reject the null hypothesis in this case. This
  indicates that the husband’s educational attainment, considered as a
  whole, is significantly associated with the likelihood of having a
  wife who is more than four years younger, controlling for the wife’s
  education and current age. At least one education category differs
  significantly from the reference category.

## This next regression includes variables related to education, age, and region.

    ols_out3 <- lm(
      he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + AGE + as.factor(REGION),
      data = trad_data
    )
    summary(ols_out3)

    ## 
    ## Call:
    ## lm(formula = he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + 
    ##     AGE + as.factor(REGION), data = trad_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -0.5235 -0.2636 -0.2246  0.5307  0.8886 
    ## 
    ## Coefficients:
    ##                       Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)          5.478e-01  5.621e-03  97.453  < 2e-16 ***
    ## educ_numeric        -9.693e-03  3.049e-04 -31.798  < 2e-16 ***
    ## h_educ_numeric      -3.889e-03  3.090e-04 -12.590  < 2e-16 ***
    ## AGE                 -2.192e-03  4.138e-05 -52.979  < 2e-16 ***
    ## as.factor(REGION)12 -1.784e-03  3.631e-03  -0.491 0.623135    
    ## as.factor(REGION)21 -2.395e-02  3.566e-03  -6.717 1.86e-11 ***
    ## as.factor(REGION)22 -2.729e-02  4.026e-03  -6.779 1.21e-11 ***
    ## as.factor(REGION)31  1.334e-02  3.458e-03   3.859 0.000114 ***
    ## as.factor(REGION)32 -6.470e-03  4.183e-03  -1.547 0.121960    
    ## as.factor(REGION)33 -1.024e-03  3.714e-03  -0.276 0.782779    
    ## as.factor(REGION)41  2.862e-03  3.943e-03   0.726 0.467833    
    ## as.factor(REGION)42  1.951e-02  3.545e-03   5.506 3.68e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.4307 on 412263 degrees of freedom
    ## Multiple R-squared:  0.01283,    Adjusted R-squared:  0.0128 
    ## F-statistic: 487.1 on 11 and 412263 DF,  p-value: < 2.2e-16

    coeftest(ols_out3, vcov = vcovHC)

    ## 
    ## t test of coefficients:
    ## 
    ##                        Estimate  Std. Error  t value  Pr(>|t|)    
    ## (Intercept)          5.4780e-01  5.8289e-03  93.9803 < 2.2e-16 ***
    ## educ_numeric        -9.6935e-03  3.2852e-04 -29.5063 < 2.2e-16 ***
    ## h_educ_numeric      -3.8895e-03  3.3525e-04 -11.6018 < 2.2e-16 ***
    ## AGE                 -2.1924e-03  3.9466e-05 -55.5506 < 2.2e-16 ***
    ## as.factor(REGION)12 -1.7844e-03  3.5968e-03  -0.4961 0.6198237    
    ## as.factor(REGION)21 -2.3954e-02  3.5108e-03  -6.8229 8.937e-12 ***
    ## as.factor(REGION)22 -2.7290e-02  3.9376e-03  -6.9306 4.197e-12 ***
    ## as.factor(REGION)31  1.3344e-02  3.4365e-03   3.8830 0.0001032 ***
    ## as.factor(REGION)32 -6.4701e-03  4.1499e-03  -1.5591 0.1189730    
    ## as.factor(REGION)33 -1.0240e-03  3.6969e-03  -0.2770 0.7817795    
    ## as.factor(REGION)41  2.8624e-03  3.9268e-03   0.7289 0.4660378    
    ## as.factor(REGION)42  1.9515e-02  3.5424e-03   5.5089 3.612e-08 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    modelsummary(
      list("model 3" = ols_out3),
      vcov = "HC1",
      statistic = "({std.error})",
      stars = TRUE,
      title = "Regression Results: Education and Region"
    )

<table style="width:50%;">
<caption>Regression Results: Education and Region</caption>
<colgroup>
<col style="width: 30%" />
<col style="width: 19%" />
</colgroup>
<thead>
<tr>
<th></th>
<th>model 3</th>
</tr>
</thead>
<tbody>
<tr>
<td>(Intercept)</td>
<td>0.548***</td>
</tr>
<tr>
<td></td>
<td>(0.006)</td>
</tr>
<tr>
<td>educ_numeric</td>
<td>-0.010***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
</tr>
<tr>
<td>h_educ_numeric</td>
<td>-0.004***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
</tr>
<tr>
<td>AGE</td>
<td>-0.002***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
</tr>
<tr>
<td>as.factor(REGION)12</td>
<td>-0.002</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>as.factor(REGION)21</td>
<td>-0.024***</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>as.factor(REGION)22</td>
<td>-0.027***</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>as.factor(REGION)31</td>
<td>0.013***</td>
</tr>
<tr>
<td></td>
<td>(0.003)</td>
</tr>
<tr>
<td>as.factor(REGION)32</td>
<td>-0.006</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>as.factor(REGION)33</td>
<td>-0.001</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>as.factor(REGION)41</td>
<td>0.003</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>as.factor(REGION)42</td>
<td>0.020***</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>Num.Obs.</td>
<td>412275</td>
</tr>
<tr>
<td>R2</td>
<td>0.013</td>
</tr>
<tr>
<td>R2 Adj.</td>
<td>0.013</td>
</tr>
<tr>
<td>AIC</td>
<td>475509.7</td>
</tr>
<tr>
<td>BIC</td>
<td>475651.8</td>
</tr>
<tr>
<td>Log.Lik.</td>
<td>-237741.863</td>
</tr>
<tr>
<td>F</td>
<td>480.859</td>
</tr>
<tr>
<td>RMSE</td>
<td>0.43</td>
</tr>
<tr>
<td>Std.Errors</td>
<td>HC1</td>
</tr>
</tbody><tfoot>
<tr>
<td colspan="2"><ul>
<li>p &lt; 0.1, * p &lt; 0.05, ** p &lt; 0.01, *** p &lt; 0.001</li>
</ul></td>
</tr>
</tfoot>
&#10;</table>

- This regression examines how spouses’ education, the wife’s age, and
  geographic region relate to the likelihood that the husband is more
  than four years older than his wife. Both spouses’ education levels
  and the wife’s current age are negatively and statistically
  significantly associated with this likelihood (p less than 0.001).

- Compared with the reference region (REGION 11), regions 21 and 22 have
  significantly lower probabilities of a larger age gap, while regions
  31 and 42 have significantly higher probabilities. The remaining
  regional differences are not statistically significant. Overall, the
  model is statistically significant (p less than 0.001), with an
  R-squared of 0.01283, meaning it explains approximately 1.28% of the
  variation in the outcome.

# In the last regression we will take a look at race.

    ols_out4 <- lm(
      he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + AGE + RACE + h_race + HISPAN + h_hispan,
      data = trad_data
    )

    summary(ols_out4)

    ## 
    ## Call:
    ## lm(formula = he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + 
    ##     AGE + RACE + h_race + HISPAN + h_hispan, data = trad_data)
    ## 
    ## Residuals:
    ##     Min      1Q  Median      3Q     Max 
    ## -0.6019 -0.2601 -0.2180  0.4964  0.9160 
    ## 
    ## Coefficients:
    ##                                          Estimate Std. Error t value Pr(>|t|)
    ## (Intercept)                             5.318e-01  5.108e-03 104.118  < 2e-16
    ## educ_numeric                           -9.621e-03  3.086e-04 -31.173  < 2e-16
    ## h_educ_numeric                         -4.481e-03  3.143e-04 -14.260  < 2e-16
    ## AGE                                    -2.025e-03  4.229e-05 -47.869  < 2e-16
    ## RACEBlack                               3.310e-02  5.970e-03   5.545 2.94e-08
    ## RACEAmerican Indian or Alaska Native    1.247e-02  8.401e-03   1.484 0.137721
    ## RACEChinese                             9.868e-02  7.737e-03  12.754  < 2e-16
    ## RACEJapanese                            1.582e-02  1.079e-02   1.466 0.142580
    ## RACEOther Asian or Pacific Islander     1.254e-01  4.563e-03  27.492  < 2e-16
    ## RACEOther race                          3.087e-02  5.901e-03   5.232 1.67e-07
    ## RACEtwo races                           3.176e-02  3.467e-03   9.161  < 2e-16
    ## RACEthree races                         1.604e-02  1.066e-02   1.504 0.132570
    ## h_raceBlack                             4.343e-02  5.771e-03   7.526 5.26e-14
    ## h_raceAmerican Indian or Alaska Native  2.152e-02  8.723e-03   2.467 0.013632
    ## h_raceChinese                          -8.043e-02  8.462e-03  -9.504  < 2e-16
    ## h_raceJapanese                         -1.239e-02  1.410e-02  -0.879 0.379495
    ## h_raceOther Asian or Pacific Islander  -1.888e-02  4.988e-03  -3.785 0.000154
    ## h_raceOther race                       -1.492e-02  6.147e-03  -2.428 0.015179
    ## h_racetwo races                        -1.717e-03  3.481e-03  -0.493 0.621861
    ## h_racethree races                      -1.452e-02  1.074e-02  -1.352 0.176319
    ## HISPANMexican                          -8.178e-03  4.575e-03  -1.787 0.073887
    ## HISPANPuerto Rican                     -3.611e-02  8.069e-03  -4.475 7.63e-06
    ## HISPANCuban                             2.274e-02  1.149e-02   1.980 0.047678
    ## HISPANOther                             3.856e-02  5.123e-03   7.527 5.22e-14
    ## h_hispanMexican                        -2.967e-02  4.690e-03  -6.326 2.51e-10
    ## h_hispanPuerto Rican                    1.642e-02  8.108e-03   2.026 0.042804
    ## h_hispanCuban                           2.231e-02  1.123e-02   1.986 0.047070
    ## h_hispanOther                          -8.715e-03  5.330e-03  -1.635 0.101993
    ##                                           
    ## (Intercept)                            ***
    ## educ_numeric                           ***
    ## h_educ_numeric                         ***
    ## AGE                                    ***
    ## RACEBlack                              ***
    ## RACEAmerican Indian or Alaska Native      
    ## RACEChinese                            ***
    ## RACEJapanese                              
    ## RACEOther Asian or Pacific Islander    ***
    ## RACEOther race                         ***
    ## RACEtwo races                          ***
    ## RACEthree races                           
    ## h_raceBlack                            ***
    ## h_raceAmerican Indian or Alaska Native *  
    ## h_raceChinese                          ***
    ## h_raceJapanese                            
    ## h_raceOther Asian or Pacific Islander  ***
    ## h_raceOther race                       *  
    ## h_racetwo races                           
    ## h_racethree races                         
    ## HISPANMexican                          .  
    ## HISPANPuerto Rican                     ***
    ## HISPANCuban                            *  
    ## HISPANOther                            ***
    ## h_hispanMexican                        ***
    ## h_hispanPuerto Rican                   *  
    ## h_hispanCuban                          *  
    ## h_hispanOther                             
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 0.4297 on 412247 degrees of freedom
    ## Multiple R-squared:  0.01768,    Adjusted R-squared:  0.01761 
    ## F-statistic: 274.8 on 27 and 412247 DF,  p-value: < 2.2e-16

    coeftest(ols_out4, vcov = vcovHC(ols_out4, type = "HC1"))

    ## 
    ## t test of coefficients:
    ## 
    ##                                           Estimate  Std. Error  t value
    ## (Intercept)                             5.3182e-01  5.3405e-03  99.5819
    ## educ_numeric                           -9.6209e-03  3.3263e-04 -28.9240
    ## h_educ_numeric                         -4.4814e-03  3.3989e-04 -13.1849
    ## AGE                                    -2.0245e-03  4.0325e-05 -50.2050
    ## RACEBlack                               3.3104e-02  6.5190e-03   5.0781
    ## RACEAmerican Indian or Alaska Native    1.2471e-02  8.6307e-03   1.4449
    ## RACEChinese                             9.8681e-02  8.3835e-03  11.7709
    ## RACEJapanese                            1.5823e-02  1.0748e-02   1.4722
    ## RACEOther Asian or Pacific Islander     1.2544e-01  5.0142e-03  25.0162
    ## RACEOther race                          3.0874e-02  6.1849e-03   4.9918
    ## RACEtwo races                           3.1758e-02  3.5555e-03   8.9321
    ## RACEthree races                         1.6038e-02  1.0822e-02   1.4819
    ## h_raceBlack                             4.3433e-02  6.3262e-03   6.8656
    ## h_raceAmerican Indian or Alaska Native  2.1518e-02  9.1101e-03   2.3619
    ## h_raceChinese                          -8.0425e-02  8.9618e-03  -8.9743
    ## h_raceJapanese                         -1.2393e-02  1.4181e-02  -0.8739
    ## h_raceOther Asian or Pacific Islander  -1.8879e-02  5.4424e-03  -3.4689
    ## h_raceOther race                       -1.4925e-02  6.3926e-03  -2.3347
    ## h_racetwo races                        -1.7169e-03  3.5219e-03  -0.4875
    ## h_racethree races                      -1.4520e-02  1.0824e-02  -1.3415
    ## HISPANMexican                          -8.1777e-03  4.7085e-03  -1.7368
    ## HISPANPuerto Rican                     -3.6111e-02  8.1416e-03  -4.4353
    ## HISPANCuban                             2.2744e-02  1.1993e-02   1.8964
    ## HISPANOther                             3.8560e-02  5.3736e-03   7.1759
    ## h_hispanMexican                        -2.9668e-02  4.7800e-03  -6.2067
    ## h_hispanPuerto Rican                    1.6424e-02  8.4098e-03   1.9530
    ## h_hispanCuban                           2.2305e-02  1.1615e-02   1.9205
    ## h_hispanOther                          -8.7153e-03  5.4985e-03  -1.5851
    ##                                         Pr(>|t|)    
    ## (Intercept)                            < 2.2e-16 ***
    ## educ_numeric                           < 2.2e-16 ***
    ## h_educ_numeric                         < 2.2e-16 ***
    ## AGE                                    < 2.2e-16 ***
    ## RACEBlack                              3.814e-07 ***
    ## RACEAmerican Indian or Alaska Native   0.1484819    
    ## RACEChinese                            < 2.2e-16 ***
    ## RACEJapanese                           0.1409714    
    ## RACEOther Asian or Pacific Islander    < 2.2e-16 ***
    ## RACEOther race                         5.984e-07 ***
    ## RACEtwo races                          < 2.2e-16 ***
    ## RACEthree races                        0.1383760    
    ## h_raceBlack                            6.631e-12 ***
    ## h_raceAmerican Indian or Alaska Native 0.0181802 *  
    ## h_raceChinese                          < 2.2e-16 ***
    ## h_raceJapanese                         0.3821815    
    ## h_raceOther Asian or Pacific Islander  0.0005227 ***
    ## h_raceOther race                       0.0195597 *  
    ## h_racetwo races                        0.6259175    
    ## h_racethree races                      0.1797732    
    ## HISPANMexican                          0.0824208 .  
    ## HISPANPuerto Rican                     9.195e-06 ***
    ## HISPANCuban                            0.0579108 .  
    ## HISPANOther                            7.195e-13 ***
    ## h_hispanMexican                        5.416e-10 ***
    ## h_hispanPuerto Rican                   0.0508240 .  
    ## h_hispanCuban                          0.0547977 .  
    ## h_hispanOther                          0.1129546    
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    modelsummary(
      list("model 4" = ols_out4),
      vcov = "HC1",
      statistic = "({std.error})",
      stars = TRUE,
      title = "Regression Results: Education, Race and Hispanic Origin"
    )

<table style="width:76%;">
<caption>Regression Results: Education, Race and Hispanic
Origin</caption>
<colgroup>
<col style="width: 56%" />
<col style="width: 19%" />
</colgroup>
<thead>
<tr>
<th></th>
<th>model 4</th>
</tr>
</thead>
<tbody>
<tr>
<td>(Intercept)</td>
<td>0.532***</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>educ_numeric</td>
<td>-0.010***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
</tr>
<tr>
<td>h_educ_numeric</td>
<td>-0.004***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
</tr>
<tr>
<td>AGE</td>
<td>-0.002***</td>
</tr>
<tr>
<td></td>
<td>(0.000)</td>
</tr>
<tr>
<td>RACEBlack</td>
<td>0.033***</td>
</tr>
<tr>
<td></td>
<td>(0.007)</td>
</tr>
<tr>
<td>RACEAmerican Indian or Alaska Native</td>
<td>0.012</td>
</tr>
<tr>
<td></td>
<td>(0.009)</td>
</tr>
<tr>
<td>RACEChinese</td>
<td>0.099***</td>
</tr>
<tr>
<td></td>
<td>(0.008)</td>
</tr>
<tr>
<td>RACEJapanese</td>
<td>0.016</td>
</tr>
<tr>
<td></td>
<td>(0.011)</td>
</tr>
<tr>
<td>RACEOther Asian or Pacific Islander</td>
<td>0.125***</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>RACEOther race</td>
<td>0.031***</td>
</tr>
<tr>
<td></td>
<td>(0.006)</td>
</tr>
<tr>
<td>RACEtwo races</td>
<td>0.032***</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>RACEthree races</td>
<td>0.016</td>
</tr>
<tr>
<td></td>
<td>(0.011)</td>
</tr>
<tr>
<td>h_raceBlack</td>
<td>0.043***</td>
</tr>
<tr>
<td></td>
<td>(0.006)</td>
</tr>
<tr>
<td>h_raceAmerican Indian or Alaska Native</td>
<td>0.022*</td>
</tr>
<tr>
<td></td>
<td>(0.009)</td>
</tr>
<tr>
<td>h_raceChinese</td>
<td>-0.080***</td>
</tr>
<tr>
<td></td>
<td>(0.009)</td>
</tr>
<tr>
<td>h_raceJapanese</td>
<td>-0.012</td>
</tr>
<tr>
<td></td>
<td>(0.014)</td>
</tr>
<tr>
<td>h_raceOther Asian or Pacific Islander</td>
<td>-0.019***</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>h_raceOther race</td>
<td>-0.015*</td>
</tr>
<tr>
<td></td>
<td>(0.006)</td>
</tr>
<tr>
<td>h_racetwo races</td>
<td>-0.002</td>
</tr>
<tr>
<td></td>
<td>(0.004)</td>
</tr>
<tr>
<td>h_racethree races</td>
<td>-0.015</td>
</tr>
<tr>
<td></td>
<td>(0.011)</td>
</tr>
<tr>
<td>HISPANMexican</td>
<td>-0.008+</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>HISPANPuerto Rican</td>
<td>-0.036***</td>
</tr>
<tr>
<td></td>
<td>(0.008)</td>
</tr>
<tr>
<td>HISPANCuban</td>
<td>0.023+</td>
</tr>
<tr>
<td></td>
<td>(0.012)</td>
</tr>
<tr>
<td>HISPANOther</td>
<td>0.039***</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>h_hispanMexican</td>
<td>-0.030***</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>h_hispanPuerto Rican</td>
<td>0.016+</td>
</tr>
<tr>
<td></td>
<td>(0.008)</td>
</tr>
<tr>
<td>h_hispanCuban</td>
<td>0.022+</td>
</tr>
<tr>
<td></td>
<td>(0.012)</td>
</tr>
<tr>
<td>h_hispanOther</td>
<td>-0.009</td>
</tr>
<tr>
<td></td>
<td>(0.005)</td>
</tr>
<tr>
<td>Num.Obs.</td>
<td>412275</td>
</tr>
<tr>
<td>R2</td>
<td>0.018</td>
</tr>
<tr>
<td>R2 Adj.</td>
<td>0.018</td>
</tr>
<tr>
<td>AIC</td>
<td>473512.8</td>
</tr>
<tr>
<td>BIC</td>
<td>473829.8</td>
</tr>
<tr>
<td>Log.Lik.</td>
<td>-236727.400</td>
</tr>
<tr>
<td>F</td>
<td>256.584</td>
</tr>
<tr>
<td>RMSE</td>
<td>0.43</td>
</tr>
<tr>
<td>Std.Errors</td>
<td>HC1</td>
</tr>
</tbody><tfoot>
<tr>
<td colspan="2"><ul>
<li>p &lt; 0.1, * p &lt; 0.05, ** p &lt; 0.01, *** p &lt; 0.001</li>
</ul></td>
</tr>
</tfoot>
&#10;</table>

- This regression examines how spouses’ education, age, race, and
  Hispanic origin relate to the likelihood that the husband is more than
  four years older than his wife. Both spouses’ education levels and the
  wife’s age are negatively and statistically significantly associated
  with this likelihood.
- Compared with the White reference category, several racial groups show
  significant differences, particularly Chinese and Other Asian or
  Pacific Islander wives, who have higher estimated probabilities of
  having a substantially older husband. The husband’s race also shows
  significant differences across several categories.
- Hispanic origin is also associated with the outcome for some
  categories, although not all are statistically significant. Overall,
  the model is statistically significant (p less than 0.001), with an
  R-squared of 0.01768, meaning it explains approximately 1.77% of the
  variation in the outcome.

## Joint Hypothesis tests for wife’s and husband’s race.

    linearHypothesis(
      ols_out4,
      c(
        "RACEBlack = 0",
        "RACEAmerican Indian or Alaska Native = 0",
        "RACEChinese = 0",
        "RACEJapanese = 0",
        "RACEOther Asian or Pacific Islander = 0",
        "RACEOther race = 0",
        "RACEtwo races = 0",
        "RACEthree races = 0"
      ),
      vcov. = vcovHC(ols_out4, type = "HC1")
    )

    ## 
    ## Linear hypothesis test:
    ## RACEBlack = 0
    ## RACEAmerican Indian or Alaska Native = 0
    ## RACEChinese = 0
    ## RACEJapanese = 0
    ## RACEOther Asian or Pacific Islander = 0
    ## RACEOther race = 0
    ## RACEtwo races = 0
    ## RACEthree races = 0
    ## 
    ## Model 1: restricted model
    ## Model 2: he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + 
    ##     AGE + RACE + h_race + HISPAN + h_hispan
    ## 
    ## Note: Coefficient covariance matrix supplied.
    ## 
    ##   Res.Df Df      F    Pr(>F)    
    ## 1 412255                        
    ## 2 412247  8 93.507 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    linearHypothesis(
      ols_out4,
      c(
        "h_raceBlack = 0",
        "h_raceAmerican Indian or Alaska Native = 0",
        "h_raceChinese = 0",
        "h_raceJapanese = 0",
        "h_raceOther Asian or Pacific Islander = 0",
        "h_raceOther race = 0",
        "h_racetwo races = 0",
        "h_racethree races = 0"
      ),
      vcov. = vcovHC(ols_out4, type = "HC1")
    )

    ## 
    ## Linear hypothesis test:
    ## h_raceBlack = 0
    ## h_raceAmerican Indian or Alaska Native = 0
    ## h_raceChinese = 0
    ## h_raceJapanese = 0
    ## h_raceOther Asian or Pacific Islander = 0
    ## h_raceOther race = 0
    ## h_racetwo races = 0
    ## h_racethree races = 0
    ## 
    ## Model 1: restricted model
    ## Model 2: he_more_than_4yrs_than_her ~ educ_numeric + h_educ_numeric + 
    ##     AGE + RACE + h_race + HISPAN + h_hispan
    ## 
    ## Note: Coefficient covariance matrix supplied.
    ## 
    ##   Res.Df Df      F    Pr(>F)    
    ## 1 412255                        
    ## 2 412247  8 18.979 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

## Wife’s race (`RACE`)

- The joint hypothesis test for the wife’s race is highly statistically
  significant (F = 93.507, p less than 0.001). Therefore, we reject the
  null hypothesis that all race coefficients are jointly zero. This
  indicates that the wife’s race, considered as a whole, is
  significantly associated with the likelihood of having a husband more
  than four years older, controlling for the other variables in the
  regression.

## Husband’s race (`h_race`)

- The joint hypothesis test for the husband’s race is also highly
  statistically significant (F = 18.979, p less than 0.001). Therefore,
  we reject the null hypothesis that all of the husband’s race
  coefficients are jointly zero. This indicates that the husband’s race,
  considered as a whole, is significantly associated with the likelihood
  of having a wife more than four years younger, controlling for the
  other variables.

- Comparison: Both spouses’ race variables are jointly significant,
  although the wife’s race has a larger F-statistic, suggesting stronger
  statistical evidence of an association with the outcome.

## Here are some interesting graphs that visualize the regression results for models 3 and 4.

    ggplot(trad_data, aes(x = as.factor(REGION),
                          y = he_more_than_4yrs_than_her)) +
      stat_summary(fun = mean, geom = "bar", fill = "firebrick") +
      labs(
        title = "Spousal Age Differences Across Regions",
        x = "Census Region",
        y = "Proportion with Husband More Than 4 Years Older"
      ) +
      theme_minimal()

![](hw8_files/figure-markdown_strict/unnamed-chunk-27-1.png)

    ggplot(trad_data, aes(
      x = educ_numeric,
      y = he_more_than_4yrs_than_her,
      color = RACE
    )) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(
        title = "Education and Spousal Age Differences by Race",
        x = "Wife's Education",
        y = "Probability Husband Is More Than 4 Years Older",
        color = "Wife's Race"
      ) +
      theme_minimal()

    ## `geom_smooth()` using formula = 'y ~ x'

![](hw8_files/figure-markdown_strict/unnamed-chunk-28-1.png)

    library(ggplot2)
    library(dplyr)
    library(lmtest)
    library(sandwich)

    race_results <- coeftest(
      ols_out4,
      vcov = vcovHC(ols_out4, type = "HC1")
    )

    race_plot <- data.frame(
      term = rownames(race_results),
      estimate = race_results[, 1],
      se = race_results[, 2]
    ) %>%
      filter(grepl("^RACE|^h_race", term)) %>%
      mutate(
        lower = estimate - 1.96 * se,
        upper = estimate + 1.96 * se
      )

    ggplot(race_plot, aes(
      x = estimate,
      y = reorder(term, estimate)
    )) +
      geom_vline(xintercept = 0, linetype = "dashed") +
      geom_errorbarh(
        aes(xmin = lower, xmax = upper),
        height = 0.2,
        color = "red"
      ) +
      geom_point(color = "seagreen", size = 3) +
      labs(
        title = "Race and Spousal Age Differences",
        subtitle = "Estimated coefficients with 95% robust confidence intervals",
        x = "Regression coefficient",
        y = "Race category"
      ) +
      theme_minimal()

    ## `height` was translated to `width`.

![](hw8_files/figure-markdown_strict/unnamed-chunk-29-1.png)
