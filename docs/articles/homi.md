# Homicide Mortality, Firearm Mortality, and Gun Legislation

## Abstract

A large proportion of homicides were committed with firearms. Therefore,
I am interested in the connections between datasets for the firearm
mortality and homicide mortality. The three datasets for gun
legislation, firearm mortality, and homicide mortality can be connected
by states in the U.S. The homicide mortality dataset provides
definitions of regions and the homicide mortality by state and region in
2010. With these connections and new information, analyses similar to
those in the `firearm_legis` vignette were conducted to assess possible
associational relationships between firearm mortality and a number of
predictors available in the datasets. Predictors that were discovered to
be significant include the numbers of permissive and restrictive
legislative changes, as well as the regional homicide mortality in 2010.

## Descriptive Statistics

### CDC Homicide Mortality

Code

``` r

library(dslabs)
```

    Warning: package 'dslabs' was built under R version 4.6.1

Code

``` r

#View(murders)
str(murders)
```

    'data.frame':   51 obs. of  5 variables:
     $ state     : chr  "Alabama" "Alaska" "Arizona" "Arkansas" ...
     $ abb       : chr  "AL" "AK" "AZ" "AR" ...
     $ region    : Factor w/ 4 levels "Northeast","South",..: 2 4 4 2 4 4 1 2 2 2 ...
     $ population: num  4779736 710231 6392017 2915918 37253956 ...
     $ total     : num  135 19 232 93 1257 ...

The following code calculates the murder rate for each state and shows
the top 10 states with the highest murder rates.

Code

``` r

library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

Code

``` r

murders <- murders |> mutate(murder_rate = total / population * 100000) |> arrange(desc(murder_rate))

top_murd <- murders[[6]][1:10]
top_state <- as.factor(murders[[2]][1:10])

cbind(murders[[2]][1:10], top_murd)
```

               top_murd
     [1,] "DC" "16.4527531771264"
     [2,] "LA" "7.7425810191619"
     [3,] "MO" "5.35989168009562"
     [4,] "MD" "5.07486552472378"
     [5,] "SC" "4.47532345562425"
     [6,] "DE" "4.23193686841126"
     [7,] "MI" "4.17862245083795"
     [8,] "MS" "4.04408456585236"
     [9,] "GA" "3.79032258064516"
    [10,] "AZ" "3.62952726815339"

Code

``` r

barplot(top_murd, names.arg=top_state, xlab="State", ylab="Murder Rate", ylim=c(0,20))
```

![](homi_files/figure-html/unnamed-chunk-3-1.png)

The following code calculates each state’s population as a proportional
of total population in the United States and shows the top 10 states
with the highest population proportions.

Code

``` r

murders_pop <- murders
murders_pop <- murders_pop |> mutate(population_prop=population/sum(population)) |> arrange(desc(population_prop))

top_pop <- murders_pop[[7]][1:10]
top_pop_state <- as.factor(murders_pop[[2]][1:10])

cbind(murders_pop[[2]][1:10], top_pop)
```

               top_pop
     [1,] "CA" "0.120226707808299"
     [2,] "TX" "0.0811502546205495"
     [3,] "FL" "0.0635363853616559"
     [4,] "NY" "0.0625373962172878"
     [5,] "IL" "0.0414072707999066"
     [6,] "PA" "0.0409933701672721"
     [7,] "OH" "0.03723083517727"
     [8,] "GA" "0.0320140213151677"
     [9,] "MI" "0.031896679599944"
    [10,] "NC" "0.0307731004044778"

Code

``` r

barplot(top_pop, names.arg=top_pop_state, xlab="State", ylab="Population Proportion", ylim=c(0,0.2))
```

![](homi_files/figure-html/unnamed-chunk-5-1.png)

Since the states with a higher population proportion contribute more to
the overall murder rate in the U.S., I was interested in finding the
intersection of the two lists above. It turns out that Michigan and
Georgia are on both lists.

Code

``` r

intersect(murders[[2]][1:10], murders_pop[[2]][1:10])
```

    [1] "MI" "GA"

## Analysis of Association

### Poisson Regression

Having lived in Northeastern and Midwestern states within the United
States, I am interested in whether murder rates differ between these two
regions and thus ran a similar regression analysis to that in Problem
Set 6 for these two regions. Northeastern states include New York,
Pennsylvania, Massachusetts, Connecticut, and New Jersey. Midwestern
states include Illinois, Indiana, Ohio, Michigan, and Wisconsin.

Code

``` r

northeast <- murders |> filter(abb=="CT"|abb=="NY"|abb=="PA"|abb=="MA"|abb=="NJ")
northeast_mr <- sum(northeast$total) / sum(northeast$population) * 100000
northeast_mr
```

    [1] 2.814051

The overall murder rate in the Northeastern region is about 2.81 per
100000 people according to the CDC data.

Code

``` r

midwestern <- murders |> filter(abb=="IL"|abb=="IN"|abb=="OH"|abb=="MI"|abb=="WI")

midwestern_mr <- sum(midwestern$total) / sum(midwestern$population) * 100000
midwestern_mr
```

    [1] 2.856431

The overall murder rate in the Midwestern region is about 2.86 per
100000 people according to the CDC data.

Code

``` r

NEMW <- rbind(northeast, midwestern)
NEMW_2 <- NEMW |> mutate(NEMWRegion = if_else(abb=="CT"|abb=="NY"|abb=="PA"|abb=="MA"|abb=="NJ", "northeast", "midwestern"))
NEMW_2
```

               state abb        region population total murder_rate NEMWRegion
    1   Pennsylvania  PA     Northeast   12702379   457    3.597751  northeast
    2     New Jersey  NJ     Northeast    8791894   246    2.798032  northeast
    3    Connecticut  CT     Northeast    3574097    97    2.713972  northeast
    4       New York  NY     Northeast   19378102   517    2.667960  northeast
    5  Massachusetts  MA     Northeast    6547629   118    1.802179  northeast
    6       Michigan  MI North Central    9883640   413    4.178622 midwestern
    7       Illinois  IL North Central   12830632   364    2.836961 midwestern
    8           Ohio  OH North Central   11536504   310    2.687123 midwestern
    9        Indiana  IN North Central    6483802   142    2.190073 midwestern
    10     Wisconsin  WI North Central    5686986    97    1.705649 midwestern

A new dataset was created to include information such as murder count,
population, and region categories under my definition.

Code

``` r

lm_pois = glm(total ~ NEMWRegion-1 + offset(log(population/100000)),
        family="poisson", data=NEMW_2)
summary(lm_pois)
```

    Call:
    glm(formula = total ~ NEMWRegion - 1 + offset(log(population/1e+05)),
        family = "poisson", data = NEMW_2)

    Coefficients:
                         Estimate Std. Error z value Pr(>|z|)
    NEMWRegionmidwestern  1.04957    0.02746   38.22   <2e-16 ***
    NEMWRegionnortheast   1.03463    0.02640   39.19   <2e-16 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for poisson family taken to be 1)

        Null deviance: 2329.47  on 10  degrees of freedom
    Residual deviance:  150.31  on  8  degrees of freedom
    AIC: 227.11

    Number of Fisher Scoring iterations: 4

Code

``` r

exp(confint(lm_pois))
```

    Waiting for profiling to be done...

                            2.5 %   97.5 %
    NEMWRegionmidwestern 2.705430 3.012944
    NEMWRegionnortheast  2.670952 2.962168

Taking exp() of the coefficients in the Poisson model output results in
the same murder rates as calculated from the tables above. The 95%
confidence intervals for the two regions overlap, which further
illustrates that there is no significant difference between the murder
rates of these two regions. This pleasantly aligns with my living
experiences in the two regions. 

------------------------------------------------------------------------

### Inference with Linear Model

Approaches for data preparation and regression analysis in this section
are similar to those in the `firearm_legis` document. However, instead
of by state-year, data is divided by region-year. The “region” here is
defined by the original CDC database, rather than based on my personal
interest (as is the case in the previous section). The CDC murders
dataset only has homicide mortality for 51 states in 2010, while the
datasets for RAND gun legislation and firearm mortality has observations
for multiple years. Fortunately, these datasets can be connected via
states.

Code

``` r

# data acquisition
data(gunleg, package = "finalproject")
lawdat <- gunleg
nd = lawdat

# `effdate` is a column with date values
library(lubridate)
```

    Attaching package: 'lubridate'

    The following objects are masked from 'package:base':

        date, intersect, setdiff, union

Code

``` r

nd = nd |> mutate(effdate=ymd(paste(Effective.Date.Year, Effective.Date.Month, Effective.Date.Day, sep="-")))
```

Code

``` r

# CDC Firearm Mortality
# Read and view the data
data(cdcfiremort, package = "finalproject")
cdcmort <- cdcfiremort
#View(cdcmort)

library(ggplot2)
```

    Warning: package 'ggplot2' was built under R version 4.6.2

Code

``` r

library(dplyr)
library(lubridate)
library(tidyr)
```

    Warning: package 'tidyr' was built under R version 4.6.1

Code

``` r

meanmort <- cdcmort |> group_by(YEAR) |> summarise(mean(Death.Rate))
```

Below are two plots including some states in the Northeast and South
regions respectively.

Code

``` r

library("ggplot2")
library("ggbeeswarm")
```

    Warning: package 'ggbeeswarm' was built under R version 4.6.1

Code

``` r

library("plotly")
```

    Warning: package 'plotly' was built under R version 4.6.1

    Attaching package: 'plotly'

    The following object is masked from 'package:ggplot2':

        last_plot

    The following object is masked from 'package:stats':

        filter

    The following object is masked from 'package:graphics':

        layout

Code

``` r

scat_plotter <- function(s){ # s is a character vector for states
  cdcmort |> filter(Location %in% s) |> 
   ggplot(aes(x=YEAR, y=Death.Rate, colour=Location)) + geom_point() 
}

scat_plotter(c("Connecticut", "New York", "Pennsylvania", "Massachusetts", "New Jersey", "New Hampshire"))
```

![](homi_files/figure-html/unnamed-chunk-13-1.png)

Code

``` r

library("ggplot2")
library("ggbeeswarm")
library("plotly")
scat_plotter(c("Alabama", "Arkansas", "Delaware", "Florida", "Mississippi"))
```

![](homi_files/figure-html/unnamed-chunk-14-1.png)

Code

``` r

cdcmort_murders <- cdcmort |> rename(state=Location) |> left_join(murders, by="state")

meanmort_3 <- cdcmort_murders |> group_by(YEAR, region) |> filter(YEAR!=2005) |> summarise(mean.rate=mean(Death.Rate)) |> rename(Year = YEAR)
```

    `summarise()` has regrouped the output.
    ℹ Summaries were computed grouped by YEAR and region.
    ℹ Output is grouped by YEAR.
    ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ℹ Use `summarise(.by = c(YEAR, region))` for per-operation grouping
      (`?dplyr::dplyr_by`) instead.

Code

``` r

meanmort_3 
```

    # A tibble: 44 × 3
    # Groups:   Year [11]
        Year region        mean.rate
       <int> <fct>             <dbl>
     1  2014 Northeast          6.62
     2  2014 South             13.8
     3  2014 North Central     10.3
     4  2014 West              12.7
     5  2015 Northeast          6.92
     6  2015 South             15.1
     7  2015 North Central     11.1
     8  2015 West              14.0
     9  2016 Northeast          6.97
    10  2016 South             16.0
    # ℹ 34 more rows

Code

``` r

nd_murders <- nd |> rename(state=State) |> left_join(murders, by="state")

permis_murd <- nd_murders |> filter(Effect=="Permissive", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(region, Effective.Date.Year, name="permissive_murd") |> complete(region, Effective.Date.Year = 2014:2024, fill = list(permissive_murd = 0)) |> rename(Year = Effective.Date.Year)
permis_murd
```

    # A tibble: 44 × 3
       region     Year permissive_murd
       <fct>     <int>           <int>
     1 Northeast  2014               1
     2 Northeast  2015               2
     3 Northeast  2016               0
     4 Northeast  2017               1
     5 Northeast  2018               0
     6 Northeast  2019               0
     7 Northeast  2020               0
     8 Northeast  2021               0
     9 Northeast  2022               4
    10 Northeast  2023               0
    # ℹ 34 more rows

Code

``` r

restri_murd <- nd_murders |> filter(Effect=="Restrictive", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(region, Effective.Date.Year, name="restrictive_murd") |> complete(region, Effective.Date.Year = 2014:2024, fill = list(restrictive_murd = 0)) |> rename(Year = Effective.Date.Year)
restri_murd
```

    # A tibble: 44 × 3
       region     Year restrictive_murd
       <fct>     <int>            <int>
     1 Northeast  2014                4
     2 Northeast  2015                3
     3 Northeast  2016                2
     4 Northeast  2017                0
     5 Northeast  2018               14
     6 Northeast  2019                9
     7 Northeast  2020                3
     8 Northeast  2021                3
     9 Northeast  2022                9
    10 Northeast  2023                6
    # ℹ 34 more rows

Code

``` r

handgun_murd <- nd_murders |> rename(HL = Handguns.or.Long.Guns) |> filter(HL =="handgun", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(region, Effective.Date.Year, name="handgun_murd") |> complete(region, Effective.Date.Year = 2014:2024, fill = list(handgun_murd = 0)) |> rename(Year = Effective.Date.Year)
handgun_murd
```

    # A tibble: 44 × 3
       region     Year handgun_murd
       <fct>     <int>        <int>
     1 Northeast  2014            0
     2 Northeast  2015            2
     3 Northeast  2016            0
     4 Northeast  2017            1
     5 Northeast  2018            2
     6 Northeast  2019            2
     7 Northeast  2020            0
     8 Northeast  2021            0
     9 Northeast  2022            7
    10 Northeast  2023            1
    # ℹ 34 more rows

Code

``` r

pp_murd <- nd_murders |> rename(LC = Law.Class) |> filter(LC =="prohibited possessor", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(region, Effective.Date.Year, name="pp_murd") |> complete(region, Effective.Date.Year = 2014:2024, fill = list(pp_murd = 0)) |> rename(Year = Effective.Date.Year)
pp_murd
```

    # A tibble: 44 × 3
       region     Year pp_murd
       <fct>     <int>   <int>
     1 Northeast  2014       0
     2 Northeast  2015       2
     3 Northeast  2016       2
     4 Northeast  2017       0
     5 Northeast  2018       5
     6 Northeast  2019       4
     7 Northeast  2020       0
     8 Northeast  2021       0
     9 Northeast  2022       3
    10 Northeast  2023       3
    # ℹ 34 more rows

Code

``` r

df_murd <- meanmort_3 |> left_join(restri_murd, by = c("region", "Year")) |> left_join(permis_murd, by = c("region", "Year")) |> left_join(handgun_murd, by = c("region", "Year")) |> left_join(pp_murd, by = c("region", "Year")) |>  mutate(restrictive_murd = replace_na(restrictive_murd, 0L), permissive_murd = replace_na(permissive_murd, 0L), handgun_murd = replace_na(handgun_murd, 0L), pp_murd = replace_na(pp_murd, 0L))
df_murd
```

    # A tibble: 44 × 7
    # Groups:   Year [11]
        Year region  mean.rate restrictive_murd permissive_murd handgun_murd pp_murd
       <int> <fct>       <dbl>            <int>           <int>        <int>   <int>
     1  2014 Northe…      6.62                4               1            0       0
     2  2014 South       13.8                 1               4            2       1
     3  2014 North …     10.3                 3               0            0       2
     4  2014 West        12.7                14               1            5       5
     5  2015 Northe…      6.92                3               2            2       2
     6  2015 South       15.1                 8               4            4       5
     7  2015 North …     11.1                 0               2            2       0
     8  2015 West        14.0                 7               1            1       1
     9  2016 Northe…      6.97                2               0            0       2
    10  2016 South       16.0                 5               3            4       1
    # ℹ 34 more rows

Code

``` r

murders_region <- murders |> group_by(region) |> summarise( homicide_rate_2010 = sum(total) / sum(population) * 100000, .groups = "drop")

df_murd <- df_murd |> left_join(murders_region, by = "region")
```

The code above calculates a murder rate for each region in 2010. A value
of this feature can be obtained for each row based on the region in that
row.

Code

``` r

lm_murd <- lm(mean.rate ~ restrictive_murd + permissive_murd + handgun_murd + pp_murd + homicide_rate_2010, data=df_murd)
summary(lm_murd)
```

    Call:
    lm(formula = mean.rate ~ restrictive_murd + permissive_murd +
        handgun_murd + pp_murd + homicide_rate_2010, data = df_murd)

    Residuals:
        Min      1Q  Median      3Q     Max
    -6.1755 -2.4434  0.5417  2.0486  5.7520

    Coefficients:
                       Estimate Std. Error t value Pr(>|t|)
    (Intercept)         -4.4921     4.0872  -1.099 0.278663
    restrictive_murd     0.4457     0.2051   2.173 0.036049 *
    permissive_murd      0.7222     0.5367   1.346 0.186419
    handgun_murd        -0.4181     0.5268  -0.794 0.432323
    pp_murd             -0.6991     0.3389  -2.063 0.046027 *
    homicide_rate_2010   5.5674     1.4618   3.808 0.000496 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.18 on 38 degrees of freedom
    Multiple R-squared:  0.4535,    Adjusted R-squared:  0.3816
    F-statistic: 6.307 on 5 and 38 DF,  p-value: 0.0002364

Based on the output of the linear model above and an alpha significance
level of 0.05, predictors that are significantly associated with firearm
mortality include the number of restrictive legislative changes, the
number of law classes counted as prohibited processor, and regional
homicide mortality rate in 2010.

Code

``` r

lm_murd_2 <- lm(mean.rate ~ restrictive_murd + permissive_murd, data=df_murd)
summary(lm_murd_2)
```

    Call:
    lm(formula = mean.rate ~ restrictive_murd + permissive_murd,
        data = df_murd)

    Residuals:
        Min      1Q  Median      3Q     Max
    -7.9792 -3.0568  0.1823  2.2923  7.8354

    Coefficients:
                     Estimate Std. Error t value Pr(>|t|)
    (Intercept)      10.88810    1.09470   9.946 1.72e-12 ***
    restrictive_murd  0.09609    0.13128   0.732  0.46836
    permissive_murd   1.07047    0.31689   3.378  0.00161 **
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.661 on 41 degrees of freedom
    Multiple R-squared:  0.2185,    Adjusted R-squared:  0.1804
    F-statistic: 5.732 on 2 and 41 DF,  p-value: 0.006381

Based on the output of the linear model above and an alpha significance
level of 0.05, predictors that are significantly associated with firearm
mortality include the number of permissive legislative changes. This is
different from the conclusion based on the state-year data in the
`firearm_legis` vignette, where the number of restrictive legislative
changes is significantly associated with firearm mortality.

Code

``` r

# install.packages("fixest")
library(fixest)
```

    Warning: package 'fixest' was built under R version 4.6.2

Code

``` r

fix_murd <- feols(
  mean.rate ~ permissive_murd + restrictive_murd | region + Year,
  data = df_murd,
  vcov = ~region
)
summary(fix_murd)
```

    OLS estimation, Dep. Var.: mean.rate
    Observations: 44
    Fixed-effects: region: 4,  Year: 11
    Standard-errors: Clustered (region)
                      Estimate Std. Error   t value Pr(>|t|)
    permissive_murd   0.009127   0.038336  0.238082  0.82715
    restrictive_murd -0.019159   0.010146 -1.888442  0.15539
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    RMSE: 0.601125     Adj. R2: 0.965281
                     Within R2: 0.010235

Code

``` r

# accounts for state features that remain the same over time and changes across time in all states.  
```

After adjusting for state features that remain the same over time and
changes across time in all states, the numbers of permissive and
restrictive legislative changes are not significantly associated with
firearm mortality.

Code

``` r

library(nlme)
```

    Attaching package: 'nlme'

    The following object is masked from 'package:dplyr':

        collapse

Code

``` r

lme1 = lme(mean.rate ~ permissive_murd + restrictive_murd + factor(Year), random=~1|region, data=df_murd)
summary(lme1)
```

    Linear mixed-effects model fit by REML
      Data: df_murd
           AIC      BIC    logLik
      143.5529 165.0627 -56.77644

    Random effects:
     Formula: ~1 | region
            (Intercept)  Residual
    StdDev:    4.273202 0.7535593

    Fixed effects:  mean.rate ~ permissive_murd + restrictive_murd + factor(Year)
                         Value Std.Error DF   t-value p-value
    (Intercept)      10.949095 2.1828937 28  5.015863  0.0000
    permissive_murd   0.014915 0.0932185 28  0.160000  0.8740
    restrictive_murd -0.018878 0.0360794 28 -0.523224  0.6049
    factor(Year)2015  0.905485 0.5387023 28  1.680863  0.1039
    factor(Year)2016  1.447285 0.5389952 28  2.685153  0.0120
    factor(Year)2017  1.889038 0.5647081 28  3.345158  0.0024
    factor(Year)2018  1.950339 0.5524343 28  3.530445  0.0015
    factor(Year)2019  1.953191 0.5411240 28  3.609507  0.0012
    factor(Year)2020  3.509657 0.5454388 28  6.434557  0.0000
    factor(Year)2021  4.604347 0.5398314 28  8.529231  0.0000
    factor(Year)2022  4.010683 0.5454388 28  7.353132  0.0000
    factor(Year)2023  3.709151 0.5377560 28  6.897461  0.0000
    factor(Year)2024  2.898992 0.5361496 28  5.407057  0.0000
     Correlation:
                     (Intr) prmss_ rstrc_ f(Y)2015 f(Y)2016 f(Y)2017 f(Y)2018
    permissive_murd  -0.063
    restrictive_murd -0.090 -0.017
    factor(Year)2015 -0.119 -0.131  0.069
    factor(Year)2016 -0.134 -0.003  0.151  0.499
    factor(Year)2017 -0.125 -0.211  0.259  0.511    0.505
    factor(Year)2018 -0.092 -0.038 -0.261  0.464    0.438    0.396
    factor(Year)2019 -0.112  0.089 -0.151  0.465    0.464    0.408    0.511
    factor(Year)2020 -0.133  0.214 -0.004  0.455    0.482    0.416    0.463
    factor(Year)2021 -0.127 -0.089  0.135  0.509    0.508    0.518    0.444
    factor(Year)2022 -0.106 -0.214  0.004  0.511    0.483    0.506    0.479
    factor(Year)2023 -0.116 -0.131  0.036  0.509    0.495    0.504    0.474
    factor(Year)2024 -0.122 -0.088  0.069  0.508    0.502    0.505    0.465
                     f(Y)2019 f(Y)2020 f(Y)2021 f(Y)2022 f(Y)2023
    permissive_murd
    restrictive_murd
    factor(Year)2015
    factor(Year)2016
    factor(Year)2017
    factor(Year)2018
    factor(Year)2019
    factor(Year)2020  0.500
    factor(Year)2021  0.458    0.463
    factor(Year)2022  0.462    0.432    0.501
    factor(Year)2023  0.471    0.456    0.505    0.512
    factor(Year)2024  0.471    0.467    0.507    0.504    0.506

    Standardized Within-Group Residuals:
             Min           Q1          Med           Q3          Max
    -1.959140029 -0.438955336 -0.007825623  0.352458603  2.047739113

    Number of Observations: 44
    Number of Groups: 4 

In the lme model above, while firearm mortality has a statistically
significant association with most years, it does not have statistically
significant associations with the numbers of permissive and restrictive
legislative changes.

------------------------------------------------------------------------

### TabICL Prediction

During my discussions with research mentors earlier this semester, I
learned that tabular foundation models may have an advantage over other
prediction models when the sample size is relatively small. The
region-year dataset constructed above provides an opportunity to test
the TabICL model under this setting. Previously predictions were made
for firearm mortality based on state-year data, which had a sample size
of 561. Here, an attempt is made to predict firearm mortality based on
region-year data with a sample size of only 44. To make the results as
comparable as possible with the `firearm_legis` vignette, I ran
prediction models without and with the homicide mortality in 2010
provided by the murders dataset as an additional predictor.

Code

``` r

# install.packages("reticulate")
library(reticulate)
```

    Warning: package 'reticulate' was built under R version 4.6.2

Code

``` r

py_require(c("tabicl", "pandas"))
pd <- import("pandas")
np <- import("numpy")
tabicl <- import("tabicl")
```

Code

``` r

pd <- reticulate::import("pandas")
np <- reticulate::import("numpy")

train <- df_murd |> filter(Year <= 2020)
test  <- df_murd |> filter(Year >= 2021)

X_train <- train |> select(region, Year, permissive_murd, restrictive_murd, handgun_murd, pp_murd)
X_train_py <- pd$DataFrame(X_train)
y_train <- train$mean.rate
y_train_py <- np$array(as.numeric(y_train), dtype = "float64")

X_test <- test |> select(region, Year, permissive_murd, restrictive_murd, handgun_murd, pp_murd)
X_test_py  <- pd$DataFrame(X_test)
y_test <- test$mean.rate
```

Code

``` r

tabicl_model <- tabicl$TabICLRegressor()
tabicl_model$fit(X_train_py, y_train_py)
```

    TabICLRegressor()

Code

``` r

tabicl_pred <- as.numeric(tabicl_model$predict(X_test_py))

MAE  <- mean(abs(y_test - tabicl_pred))
RMSE <- sqrt(mean((y_test - tabicl_pred)^2))
MAE
```

    [1] 2.177435

Code

``` r

RMSE
```

    [1] 2.848422

Code

``` r

plot(tabicl_pred, y_test)
abline(a=0, b=1)
```

![](homi_files/figure-html/unnamed-chunk-29-1.png)

Code

``` r

r2_test <- 1 - sum((y_test - tabicl_pred)^2) /
  sum((y_test - mean(y_test))^2)
r2_test
```

    [1] 0.5654408

Without the 2010 homicide mortality rate as a predictor, the model
achived an adjusted R squared of about 0.57, MAE of 2.177435, and RMSE
of 2.848422.

Code

``` r

pd <- reticulate::import("pandas")
np <- reticulate::import("numpy")

train <- df_murd |> filter(Year <= 2020)
test  <- df_murd |> filter(Year >= 2021)

X_train <- train |> select(region, Year, permissive_murd, restrictive_murd, handgun_murd, pp_murd, homicide_rate_2010)
X_train_py <- pd$DataFrame(X_train)
y_train <- train$mean.rate
y_train_py <- np$array(as.numeric(y_train), dtype = "float64")

X_test <- test |> select(region, Year, permissive_murd, restrictive_murd, handgun_murd, pp_murd, homicide_rate_2010)
X_test_py  <- pd$DataFrame(X_test)
y_test <- test$mean.rate
```

Code

``` r

tabicl_model <- tabicl$TabICLRegressor()
tabicl_model$fit(X_train_py, y_train_py)
```

    TabICLRegressor()

Code

``` r

tabicl_pred <- as.numeric(tabicl_model$predict(X_test_py))

MAE  <- mean(abs(y_test - tabicl_pred))
RMSE <- sqrt(mean((y_test - tabicl_pred)^2))
MAE
```

    [1] 1.210562

Code

``` r

RMSE
```

    [1] 1.759036

Code

``` r

plot(tabicl_pred, y_test)
abline(a=0, b=1)
```

![](homi_files/figure-html/unnamed-chunk-33-1.png)

Code

``` r

r2_test <- 1 - sum((y_test - tabicl_pred)^2) /
  sum((y_test - mean(y_test))^2)
r2_test
```

    [1] 0.8342743

With the 2010 homicide mortality rate as a predictor, the model achived
an adjusted R squared of about 0.83, MAE of 1.210562, and RMSE of
1.759036. Despite the small dataset, prediction accuracy can be improved
with additional regional information on homicide mortality rate. It is
possible that the homicide mortality rate in 2010 provides some signals
for the safety status of the region, which can be helpful for predicting
firearm mortality.

Limitations: The dataset by region-state is rather small. A larger
sample size may be warranted for evaluating the prediction model and
drawing valid inference conclusions, since the TabICL model can overfit
and non-generalizable associational conclusions may have been drawn due
to randomness. Furthermore, the CDC murders dataset only provides
homicide mortality in 2010, and data from 16 years ago may not reflect
the current situations of the states. Last but not least, similar to the
`firearm_legis` vignette, a greater variety of machine learning
approaches can be tested to find the best model for prediction.

------------------------------------------------------------------------

AI use: The AI model used is the OpenAI GPT-6 Luna in the Harvard
Sandbox. Prompts: How to understand the fixed-effects model under this
context, is residual standard error the same as RMSE (not really, they
have different denominator). Does my grouping by region-year and use of
nlme random-effects models make sense here (mostly, but the chatbot did
not like the small sample size). Asked AI to check a few of my
interpretations (it strongly emphasized that I can only state that this
is a study of associations). What is the best way to split the
state-year or region-year data into training and test sets (followed the
suggestions of using older years as training and newer years as
testing). Whether using TabICL for prediction makes sense in this
context (yes). How to fix Quarto rendering errors (setwd). Why pkgdown
failed while building the site (should have removed the archive folder).
why article pages had the same title (needed to change the yaml header).
Where to put Quarto settings such as code-fold (in the YAML header).
Give me fives states for Northeastern, Midwestern, and West Coast
states. Whether code selecting Northeast and Midwest states had syntax
errors. if I have two vectors, how to find the overlapping elements (the
intersect function)
