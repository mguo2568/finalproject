# Firearm Mortality and Gun Legislation

## Abstract

Having been raised in a country that does not allow civilians to carry
guns and recently watched the TV series, “The Blacklist”, I am
interested in using quantitative approaches to explore the relationship
between firearm mortality and gun-related legislative changes. After
some initial exploratory data analysis, I used regression and machine
learning methods to explore possible associational relationships.
Significant linear relationship was found between the number of
restrictive legislative changes and firearm mortality, and the tabular
foundation model, TabICL, achieved decent accuracy for predicting
firearm mortality based on a number of predictors in the RAND dataset.

## Descriptive Statistics

### CDC Firearm Mortality

Code

``` r

# CDC Firearm Mortality
# Read and view the data
data(cdcfiremort, package = "finalproject")
cdcmort <- cdcfiremort
#View(cdcmort)
str(cdcmort)
```

    'data.frame':   612 obs. of  5 variables:
     $ YEAR      : int  2024 2024 2024 2024 2024 2024 2024 2024 2024 2024 ...
     $ Location  : chr  "Alabama" "Alaska" "Arizona" "Arkansas" ...
     $ Death.Rate: num  23.7 24.4 16.9 20.6 7 15.3 5.8 11.8 19.7 12.7 ...
     $ Deaths.   : int  1212 182 1331 638 2853 961 224 123 148 3191 ...
     $ URL       : chr  "/nchs/state-stats/states/al.html" "/nchs/state-stats/states/ak.html" "/nchs/state-stats/states/az.html" "/nchs/state-stats/states/ar.html" ...

Since the source suggests that the death rates have been adjusted by
population size and age, average death rate of each year is calculated
as the mean of the states’ death rates in a given year.

Code

``` r

library(ggplot2)
```

    Warning: package 'ggplot2' was built under R version 4.6.2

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

meanmort <- cdcmort |> group_by(YEAR) |> summarise(mean(Death.Rate))
meanmort
```

    # A tibble: 12 × 2
        YEAR `mean(Death.Rate)`
       <int>              <dbl>
     1  2005               11.1
     2  2014               11.4
     3  2015               12.5
     4  2016               13.1
     5  2017               13.5
     6  2018               13.5
     7  2019               13.5
     8  2020               15.3
     9  2021               16.5
    10  2022               15.8
    11  2023               15.5
    12  2024               14.6

There is missing data between 2006 and 2013. For 2016 and beyond, there
is an overall decreasing trend in average firearm mortality rate in the
United States.

Code

``` r

plot(unique(cdcmort$YEAR), meanmort[[2]], ylim=c(0,20), xlab="Year", ylab="Average Firearm Mortality Rate")
```

![](firearm_legis_files/figure-html/unnamed-chunk-3-1.png)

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

box_plotter <- function(years){ # years is a numeric vector of years
  myp <- cdcmort |>
  filter(YEAR %in% years) |>
  ggplot(aes(
    x = factor(YEAR),
    y = Death.Rate,
    text = paste("Location:", Location,
                 "<br>Death rate:", round(Death.Rate, 2))
  )) +
  geom_boxplot(outlier.shape = NA, alpha = 0.25, width = 0.45) +
  geom_beeswarm(size = 1.8, alpha = 0.6)

ggplotly(myp, tooltip = "text")
}
box_plotter(c(2014, 2015, 2016, 2017, 2018, 2019))
```

Code

``` r

library("ggplot2")
library("ggbeeswarm")
library("plotly")
box_plotter(c(2020, 2021, 2022, 2023, 2024))
```

### RAND Gun Legislation

Code

``` r

# data acquisition
data(gunleg, package = "finalproject")
lawdat <- gunleg
nd = lawdat
```

Code

``` r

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

#View(nd)
str(nd)
```

    'data.frame':   1902 obs. of  24 variables:
     $ Law.ID                                   : chr  "AK1002" "AK1003" "AK1004" "AK1005" ...
     $ State                                    : chr  "Alaska" "Alaska" "Alaska" "Alaska" ...
     $ State.Postal.Abbreviation                : chr  "AK" "AK" "AK" "AK" ...
     $ FIPS.Code                                : int  2 2 2 2 2 2 2 2 2 2 ...
     $ Law.Class..num.                          : int  2 2 2 3 3 7 7 7 7 10 ...
     $ Law.Class                                : chr  "carrying a concealed weapon (ccw)" "carrying a concealed weapon (ccw)" "carrying a concealed weapon (ccw)" "castle doctrine" ...
     $ Law.Class.Subtype                        : chr  "prohibited" "shall issue" "shall issue (permit not required)" "traditional" ...
     $ Handguns.or.Long.Guns                    : chr  "handgun" "handgun" "handgun" "handgun and long gun" ...
     $ Effect                                   : chr  "Restrictive" "Permissive" "Permissive" "Permissive" ...
     $ Type.of.Change                           : chr  "Implement" "Modify" "Modify" "Modify" ...
     $ Effective.Date.Note                      : chr  "See additional notes and comments about this date" "" "" "Not sure about day + month, so using January 1." ...
     $ Effective.Date.Year                      : int  1978 1994 2003 1978 2006 1980 1992 1980 1992 1996 ...
     $ Effective.Date.Month                     : int  1 10 9 1 9 1 9 1 9 7 ...
     $ Effective.Date.Day                       : int  1 1 9 1 13 1 14 1 14 1 ...
     $ Statutory.Citation                       : chr  "Alaska Stat. § 11.55.010" "Alaska Stat. § 18.65.700 et seq." "Permit-less CCW allowed through change to Alaska Stat. § 11.61.220; Permit rules described in Alaska Stat. § 18.65.700 et seq." "Alaska Stat. § 11.81.335" ...
     $ Content                                  : chr  "It is unlawful for a person to carry concealed about his person, in any manner, [enumerated weapons]." "Sec. 18.65.700. Permit to carry a concealed handgun.\n(a) The department shall issue a permit to carry a concea"| __truncated__ "§ 11.61.220(a) A person commits the crime of misconduct involving weapons in the fifth degree if the person\n(1"| __truncated__ "b) A person may not use deadly force under this section if the person knows that, with complete personal safety"| __truncated__ ...
     $ Supersession.Date.Year                   : int  1994 2003 NA 2006 2013 NA NA NA NA NA ...
     $ Supersession.Date.Month                  : int  10 9 NA 9 9 NA NA NA NA NA ...
     $ Supersession.Date.Day                    : int  1 9 NA 13 18 NA NA NA NA NA ...
     $ Age.for.Minimum.Age.Laws                 : int  NA NA NA NA NA 16 18 16 18 NA ...
     $ Length.of.Waiting.Period..days..handguns.: chr  "" "" "" "" ...
     $ Additional.Context.and.Notes             : chr  "Prior law prohibiting concealed carry enacted before 1966. Carl Bakal, \"The Right to Bear Arms.\". Replaced by"| __truncated__ "" "Permitting system maintained for residents seeking reciprocity with other states or \"those who seek to be exem"| __truncated__ "See 2006 S.B. No. 200 Ch. 68." ...
     $ Discrepancies                            : chr  "" "" "" "" ...
     $ effdate                                  : Date, format: "1978-01-01" "1994-10-01" ...

No observation has missing data in the effect (permissive or
restrictive) of the law.

Code

``` r

any(is.na(nd$Effect))
```

    [1] FALSE

Based on the histogram, the number of permissive legislative changes
first decreased, then increased, and then decreased approximately during
the period of 2014 to 2024.

Code

``` r

library(plotly)
g1 = ggplot(nd |> filter(Effect=="Permissive", effdate > ymd("2005-01-01")), 
   aes(x=effdate, text=paste(State,Law.Class))) + geom_histogram(binwidth=365) +
   ggtitle("Counts of permissive legislative changes after 2005")
ggplotly(g1)
```

Based on visual inspection there are some fluctuations in the number of
restrictive legislative changes during 2014 to 2024. More rigorous
statistical analysis is required to further investigate the trends of
legislative changes and their associations with other variables.

Code

``` r

library(plotly)
g2 = ggplot(nd |> filter(Effect=="Restrictive", effdate > ymd("2005-01-01")), 
   aes(x=effdate, text=paste(State,Law.Class))) + geom_histogram(binwidth=365) +
   ggtitle("Counts of restrictive legislative changes after 2005")
ggplotly(g2)
```

## Data Preparation

I initially regressed the 11 mean firearm death rates between 2014 and
2024 on the number of permissive and restrictive legislative changes. I
then realized that a sample size of 10 may be too small to draw any
meaningful conclusions. Therefore, I used various dplyr functions below
to create a dataset that contains, by state and year, number of
permissive legislative changes, number of restrictive legislative
changes, firearm death rate, number of laws regarding handgun, and the
number of law classes counted as prohibited processor. According to a
brief online research, hand guns are more closely related to firearm
mortality compared to long guns. Meanwhile, based on a quick side
calculation in the R Console, prohibited processor is the most common
law class for the time period between 2014 and 2024.

Code

``` r

library(dplyr)
library(tidyr)
```

    Warning: package 'tidyr' was built under R version 4.6.1

Code

``` r

library(lubridate)
permis <- nd |> filter(Effect=="Permissive", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(State, Effective.Date.Year) |> complete(State, Effective.Date.Year = 2014:2024, fill = list(n = 0)) |> rename(Year = Effective.Date.Year)
permis
```

    # A tibble: 429 × 3
       State    Year     n
       <chr>   <int> <int>
     1 Alabama  2014     0
     2 Alabama  2015     1
     3 Alabama  2016     0
     4 Alabama  2017     0
     5 Alabama  2018     0
     6 Alabama  2019     0
     7 Alabama  2020     0
     8 Alabama  2021     0
     9 Alabama  2022     0
    10 Alabama  2023     1
    # ℹ 419 more rows

Code

``` r

restri <- nd |> filter(Effect=="Restrictive", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(State, Effective.Date.Year) |> complete(State, Effective.Date.Year = 2014:2024, fill = list(n = 0)) |> rename(Year = Effective.Date.Year)
restri
```

    # A tibble: 396 × 3
       State    Year     n
       <chr>   <int> <int>
     1 Alabama  2014     0
     2 Alabama  2015     5
     3 Alabama  2016     0
     4 Alabama  2017     0
     5 Alabama  2018     0
     6 Alabama  2019     0
     7 Alabama  2020     0
     8 Alabama  2021     0
     9 Alabama  2022     0
    10 Alabama  2023     0
    # ℹ 386 more rows

Code

``` r

meanmort_2 <- cdcmort |> group_by(YEAR, Location) |> filter(YEAR!=2005) |> summarise(mean.rate=mean(Death.Rate)) |> rename(State = Location) |> rename(Year = YEAR)
```

    `summarise()` has regrouped the output.
    ℹ Summaries were computed grouped by YEAR and Location.
    ℹ Output is grouped by YEAR.
    ℹ Use `summarise(.groups = "drop_last")` to silence this message.
    ℹ Use `summarise(.by = c(YEAR, Location))` for per-operation grouping
      (`?dplyr::dplyr_by`) instead.

Code

``` r

meanmort_2
```

    # A tibble: 561 × 3
    # Groups:   Year [11]
        Year State                mean.rate
       <int> <chr>                    <dbl>
     1  2014 Alabama                   16.9
     2  2014 Alaska                    19.2
     3  2014 Arizona                   13.5
     4  2014 Arkansas                  16.6
     5  2014 California                 7.4
     6  2014 Colorado                  12.2
     7  2014 Connecticut                5
     8  2014 Delaware                  11.1
     9  2014 District of Columbia      11.7
    10  2014 Florida                   11.5
    # ℹ 551 more rows

Code

``` r

handgun <- nd |> rename(HL = Handguns.or.Long.Guns) |> filter(HL =="handgun", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(State, Effective.Date.Year) |> complete(State, Effective.Date.Year = 2014:2024, fill = list(n = 0)) |> rename(Year = Effective.Date.Year)
handgun
```

    # A tibble: 484 × 3
       State    Year     n
       <chr>   <int> <int>
     1 Alabama  2014     0
     2 Alabama  2015     2
     3 Alabama  2016     0
     4 Alabama  2017     0
     5 Alabama  2018     0
     6 Alabama  2019     0
     7 Alabama  2020     0
     8 Alabama  2021     0
     9 Alabama  2022     0
    10 Alabama  2023     1
    # ℹ 474 more rows

Code

``` r

pp <- nd |> rename(LC = Law.Class) |> filter(LC =="prohibited possessor", effdate >= ymd("2014-01-01"), effdate < ymd("2025-01-01")) |> count(State, Effective.Date.Year) |> complete(State, Effective.Date.Year = 2014:2024, fill = list(n = 0)) |> rename(Year = Effective.Date.Year)
pp
```

    # A tibble: 341 × 3
       State    Year     n
       <chr>   <int> <int>
     1 Alabama  2014     0
     2 Alabama  2015     4
     3 Alabama  2016     0
     4 Alabama  2017     0
     5 Alabama  2018     0
     6 Alabama  2019     0
     7 Alabama  2020     0
     8 Alabama  2021     0
     9 Alabama  2022     0
    10 Alabama  2023     0
    # ℹ 331 more rows

Code

``` r

df <- meanmort_2 |> left_join(restri, by = c("State", "Year")) |> left_join(permis, by = c("State", "Year")) |> left_join(handgun, by = c("State", "Year")) |> left_join(pp, by = c("State", "Year")) |> rename(restrictive=n.x, permissive=n.y, mean.mort.rate=mean.rate, handgun=n.x.x, pp=n.y.y) |>  mutate(permissive = replace_na(permissive, 0L), restrictive = replace_na(restrictive, 0L), handgun = replace_na(handgun, 0L), pp = replace_na(pp, 0L))
df
```

    # A tibble: 561 × 7
    # Groups:   Year [11]
        Year State               mean.mort.rate restrictive permissive handgun    pp
       <int> <chr>                        <dbl>       <int>      <int>   <int> <int>
     1  2014 Alabama                       16.9           0          0       0     0
     2  2014 Alaska                        19.2           1          0       0     1
     3  2014 Arizona                       13.5           1          0       0     1
     4  2014 Arkansas                      16.6           0          0       0     0
     5  2014 California                     7.4           3          0       1     0
     6  2014 Colorado                      12.2           0          0       0     0
     7  2014 Connecticut                    5             3          1       0     0
     8  2014 Delaware                      11.1           0          0       0     0
     9  2014 District of Columb…           11.7           0          1       1     0
    10  2014 Florida                       11.5           0          0       0     0
    # ℹ 551 more rows

## Analysis of Association

### Inference

In this section, a number of linear models are used to assess the
association between firearm mortality and the predictor variables in the
`df` dataset.

Code

``` r

lm1 <- lm(mean.mort.rate ~ permissive, data=df)
summary(lm1)
```

    Call:
    lm(formula = mean.mort.rate ~ permissive, data = df)

    Residuals:
        Min      1Q  Median      3Q     Max
    -11.866  -3.381  -0.381   3.719  19.919

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)
    (Intercept)  13.9810     0.2569  54.416   <2e-16 ***
    permissive    0.8848     0.5802   1.525    0.128
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 5.761 on 559 degrees of freedom
    Multiple R-squared:  0.004142,  Adjusted R-squared:  0.002361
    F-statistic: 2.325 on 1 and 559 DF,  p-value: 0.1279

The association between the number of permissive legislative changes and
firearm mortality is not statistically significant (p-value of 0.128
greater than 0.05) when `permissive` is the only predictor in the model.

Code

``` r

plot(lm1)
```

![](firearm_legis_files/figure-html/unnamed-chunk-19-1.png)

![](firearm_legis_files/figure-html/unnamed-chunk-19-2.png)

![](firearm_legis_files/figure-html/unnamed-chunk-19-3.png)

![](firearm_legis_files/figure-html/unnamed-chunk-19-4.png)

The number of legislative changes here are not truly continuous. Also,
there is some but not severe deviation from the normality assumption
based on the QQ plot.

Code

``` r

lm2 <- lm(mean.mort.rate ~ restrictive, data=df)
summary(lm2)
```

    Call:
    lm(formula = mean.mort.rate ~ restrictive, data = df)

    Residuals:
         Min       1Q   Median       3Q      Max
    -11.9607  -3.3607  -0.4752   3.6393  19.4393

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)
    (Intercept)  14.4607     0.2562  56.442  < 2e-16 ***
    restrictive  -0.8855     0.2222  -3.986 7.62e-05 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 5.693 on 559 degrees of freedom
    Multiple R-squared:  0.02763,   Adjusted R-squared:  0.02589
    F-statistic: 15.89 on 1 and 559 DF,  p-value: 7.621e-05

The association between the number of restrictive legislative changes
and firearm mortality is statistically significant (p-value of 0.00017
smaller than 0.05) when `restrictive` is the only predictor in the
model. For one increase in the number of restrictive legislative
changes, firearm mortality is expected to decrease by about 0.8 on
average, according to this sample data.

Code

``` r

plot(lm2)
```

![](firearm_legis_files/figure-html/unnamed-chunk-21-1.png)

![](firearm_legis_files/figure-html/unnamed-chunk-21-2.png)

![](firearm_legis_files/figure-html/unnamed-chunk-21-3.png)

![](firearm_legis_files/figure-html/unnamed-chunk-21-4.png)

Code

``` r

lm3 <- lm(mean.mort.rate ~ restrictive + permissive, data=df)
summary(lm3)
```

    Call:
    lm(formula = mean.mort.rate ~ restrictive + permissive, data = df)

    Residuals:
         Min       1Q   Median       3Q      Max
    -11.8288  -3.4288  -0.4288   3.5712  19.5712

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)
    (Intercept)  14.3288     0.2677  53.531  < 2e-16 ***
    restrictive  -0.8973     0.2219  -4.043 6.02e-05 ***
    permissive    0.9581     0.5727   1.673   0.0949 .
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 5.684 on 558 degrees of freedom
    Multiple R-squared:  0.03248,   Adjusted R-squared:  0.02902
    F-statistic: 9.368 on 2 and 558 DF,  p-value: 9.966e-05

When we include both the numbers of restrictive and permissive
legislative changes in the linear model, `restrictive` is still
significant at the 0.05 level, while `permissive` is significant at the
0.1 level.

Code

``` r

lm4 <- lm(mean.mort.rate ~ restrictive * permissive, data=df)
summary(lm4)
```

    Call:
    lm(formula = mean.mort.rate ~ restrictive * permissive, data = df)

    Residuals:
         Min       1Q   Median       3Q      Max
    -11.8383  -3.4383  -0.4101   3.6498  19.5617

    Coefficients:
                           Estimate Std. Error t value Pr(>|t|)
    (Intercept)             14.3383     0.2704  53.021  < 2e-16 ***
    restrictive             -0.9281     0.2525  -3.675 0.000261 ***
    permissive               0.9119     0.6007   1.518 0.129561
    restrictive:permissive   0.1322     0.5149   0.257 0.797408
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 5.689 on 557 degrees of freedom
    Multiple R-squared:  0.0326,    Adjusted R-squared:  0.02739
    F-statistic: 6.257 on 3 and 557 DF,  p-value: 0.0003506

There seems to be no interaction between the number of permissive
legislative changes and the number of restrictive legislative changes,
since the p-value for the interaction term is 0.867370, which is greater
than the alpha significance level of 0.05.

Code

``` r

lm5 <- lm(mean.mort.rate ~ restrictive + permissive + handgun + pp, data=df)
summary(lm5)
```

    Call:
    lm(formula = mean.mort.rate ~ restrictive + permissive + handgun +
        pp, data = df)

    Residuals:
         Min       1Q   Median       3Q      Max
    -11.8208  -3.4208  -0.4208   3.5939  19.5792

    Coefficients:
                Estimate Std. Error t value Pr(>|t|)
    (Intercept)  14.3208     0.2688  53.267   <2e-16 ***
    restrictive  -0.9588     0.3560  -2.693   0.0073 **
    permissive    1.0854     0.8737   1.242   0.2146
    handgun      -0.1800     0.9100  -0.198   0.8433
    pp            0.3143     0.6766   0.465   0.6425
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 5.693 on 556 degrees of freedom
    Multiple R-squared:  0.03299,   Adjusted R-squared:  0.02603
    F-statistic: 4.742 on 4 and 556 DF,  p-value: 0.0009067

It seems that `handgun` and `pp` are not very helpful for explaining the
variations in firearm mortality.

Code

``` r

# install.packages("fixest")
library(fixest)
```

    Warning: package 'fixest' was built under R version 4.6.2

Code

``` r

lm6 <- feols(
  mean.mort.rate ~ permissive + restrictive | State + Year,
  data = df,
  vcov = ~State
)
summary(lm6)
```

    OLS estimation, Dep. Var.: mean.mort.rate
    Observations: 561
    Fixed-effects: State: 51,  Year: 11
    Standard-errors: Clustered (State)
                 Estimate Std. Error   t value Pr(>|t|)
    permissive  -0.076480   0.185782 -0.411664  0.68235
    restrictive  0.016926   0.061778  0.273986  0.78522
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    RMSE: 1.36532     Adj. R2: 0.936884
                    Within R2: 5.734e-4

Code

``` r

# accounts for state features that remain the same over time and changes across time in all states.  
```

lm6 is an alternative linear model suggested by AI. After adjusting for
state features that remain the same over time and changes across time in
all states, the numbers of permissive and restrictive legislative
changes are not associated with firearm mortality in a significant way.

Code

``` r

cor.test(df$mean.mort.rate, df$permissive,
         method = "spearman", exact = FALSE)
```

        Spearman's rank correlation rho

    data:  df$mean.mort.rate and df$permissive
    S = 27194865, p-value = 0.0727
    alternative hypothesis: true rho is not equal to 0
    sample estimates:
           rho
    0.07583194 

Code

``` r

cor.test(df$mean.mort.rate, df$restrictive,
         method = "spearman", exact = FALSE)
```

        Spearman's rank correlation rho

    data:  df$mean.mort.rate and df$restrictive
    S = 35849567, p-value = 1.773e-07
    alternative hypothesis: true rho is not equal to 0
    sample estimates:
           rho
    -0.2182824 

There is statistically significant correlation between firearm mortality
and the number of restrictive legislative changes. This result aligns
with the output from the linear models above.

Code

``` r

library(nlme)
```

    Attaching package: 'nlme'

    The following object is masked from 'package:dplyr':

        collapse

Code

``` r

lme1 = lme(mean.mort.rate ~ permissive + restrictive + factor(Year), random=~1|State, data=df)
summary(lme1)
```

    Linear mixed-effects model fit by REML
      Data: df
           AIC     BIC    logLik
      2298.196 2362.79 -1134.098

    Random effects:
     Formula: ~1 | State
            (Intercept) Residual
    StdDev:    5.439413 1.449133

    Fixed effects:  mean.mort.rate ~ permissive + restrictive + factor(Year)
                         Value Std.Error  DF   t-value p-value
    (Intercept)      11.449017 0.7888551 498 14.513460  0.0000
    permissive       -0.067867 0.1552702 498 -0.437089  0.6622
    restrictive       0.009425 0.0638815 498  0.147540  0.8828
    factor(Year)2015  1.020418 0.2871789 498  3.553247  0.0004
    factor(Year)2016  1.625193 0.2871925 498  5.658897  0.0000
    factor(Year)2017  2.107650 0.2881971 498  7.313223  0.0000
    factor(Year)2018  2.006217 0.2876613 498  6.974234  0.0000
    factor(Year)2019  2.074107 0.2872851 498  7.219680  0.0000
    factor(Year)2020  3.814915 0.2873746 498 13.275059  0.0000
    factor(Year)2021  5.076689 0.2872356 498 17.674304  0.0000
    factor(Year)2022  4.338026 0.2873746 498 15.095371  0.0000
    factor(Year)2023  4.072989 0.2871368 498 14.184841  0.0000
    factor(Year)2024  3.168107 0.2870920 498 11.035163  0.0000
     Correlation:
                     (Intr) prmssv rstrct f(Y)2015 f(Y)2016 f(Y)2017 f(Y)2018
    permissive       -0.019
    restrictive      -0.032 -0.118
    factor(Year)2015 -0.182 -0.034  0.021
    factor(Year)2016 -0.183 -0.005  0.039  0.500
    factor(Year)2017 -0.182 -0.061  0.076  0.501    0.500
    factor(Year)2018 -0.179 -0.002 -0.068  0.497    0.496    0.492
    factor(Year)2019 -0.181  0.026 -0.042  0.498    0.497    0.493    0.501
    factor(Year)2020 -0.183  0.053 -0.006  0.497    0.499    0.494    0.498
    factor(Year)2021 -0.182 -0.025  0.037  0.501    0.501    0.501    0.496
    factor(Year)2022 -0.181 -0.053  0.006  0.501    0.499    0.500    0.498
    factor(Year)2023 -0.181 -0.033  0.012  0.501    0.500    0.500    0.498
    factor(Year)2024 -0.182 -0.023  0.020  0.501    0.500    0.500    0.497
                     f(Y)2019 f(Y)2020 f(Y)2021 f(Y)2022 f(Y)2023
    permissive
    restrictive
    factor(Year)2015
    factor(Year)2016
    factor(Year)2017
    factor(Year)2018
    factor(Year)2019
    factor(Year)2020  0.500
    factor(Year)2021  0.497    0.497
    factor(Year)2022  0.497    0.496    0.500
    factor(Year)2023  0.498    0.497    0.500    0.501
    factor(Year)2024  0.498    0.498    0.501    0.500    0.500

    Standardized Within-Group Residuals:
            Min          Q1         Med          Q3         Max
    -3.49527498 -0.52199115 -0.02558308  0.47966932  7.17785915

    Number of Observations: 561
    Number of Groups: 51 

Taken into account the fact that data obtained repeatedly from a state
can be correlated, I also tried the lme function above. One can see that
the numbers of permissive and restrictive legislative changes are not
significantly associated with firearm mortality from the output.

Code

``` r

library(emmeans)
```

    Warning: package 'emmeans' was built under R version 4.6.2

    Welcome to emmeans.
    Caution: You lose important information if you filter this package's results.
    See '? untidy'

Code

``` r

emmeans(lme1, ~permissive)
```

     permissive emmean    SE df lower.CL upper.CL
          0.143   14.1 0.764 50     12.6     15.6

    Results are averaged over the levels of: Year
    Degrees-of-freedom method: containment
    Confidence level used: 0.95 

Code

``` r

emmeans(lme1, ~restrictive)
```

     restrictive emmean    SE df lower.CL upper.CL
           0.399   14.1 0.764 50     12.6     15.6

    Results are averaged over the levels of: Year
    Degrees-of-freedom method: containment
    Confidence level used: 0.95 

Code

``` r

emmeans(lme1, ~Year)
```

     Year emmean    SE df lower.CL upper.CL
     2014   11.4 0.788 50     9.86     13.0
     2015   12.5 0.788 50    10.88     14.0
     2016   13.1 0.788 50    11.48     14.7
     2017   13.6 0.789 50    11.97     15.1
     2018   13.4 0.789 50    11.87     15.0
     2019   13.5 0.788 50    11.93     15.1
     2020   15.3 0.788 50    13.67     16.8
     2021   16.5 0.788 50    14.94     18.1
     2022   15.8 0.788 50    14.20     17.4
     2023   15.5 0.788 50    13.93     17.1
     2024   14.6 0.788 50    13.03     16.2

    Degrees-of-freedom method: containment
    Confidence level used: 0.95 

------------------------------------------------------------------------

### Prediction

My research projects with Dr. Duan and Dr. Hejazi at Harvard Chan this
semester both involved using tabular foundation models in Python for
prediction tasks. After creating the dataset above, I was inspired to
implement a tabular foundation model to predict firearm mortality, since
the data is also in tabular format. I discovered that there are some
frictions with implementing a TabICL model in R, as subsets of the
dataset had to be changed into a python-like format below.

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

Data from 2014 to 2020 is used for training, while data from 2021 to
2024 is used for testing. Predictors include state, year, number of
permissive legal changes, number of restrictive legal changes, number of
laws regarding handguns, and the number of law classes counted as
prohibited processor.

Code

``` r

pd <- reticulate::import("pandas")
np <- reticulate::import("numpy")

df <- df |> mutate(State = as.factor(State))

train <- df |> filter(Year <= 2020)
test  <- df |> filter(Year >= 2021)

X_train <- train |> select(State, Year, permissive, restrictive, handgun, pp)
X_train_py <- pd$DataFrame(X_train)
y_train <- train$mean.mort.rate
y_train_py <- np$array(as.numeric(y_train), dtype = "float64")

X_test <- test |> select(State, Year, permissive, restrictive, handgun, pp)
X_test_py  <- pd$DataFrame(X_test)
y_test <- test$mean.mort.rate
```

A pretrained TabICL regressor is used as a basis for fine-tuning the
model. The trained model is used to predict firearm mortality from
predictors in the test set. Model evaluation metrics include MAE and
RMSE. The output shows an MAE of 1.402164 and an RMSE of 2.015408.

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

    [1] 1.393789

Code

``` r

RMSE
```

    [1] 2.005934

Code

``` r

plot(tabicl_pred, y_test)
abline(a=0, b=1)
```

![](firearm_legis_files/figure-html/unnamed-chunk-33-1.png)

Code

``` r

r2_test <- 1 - sum((y_test - tabicl_pred)^2) /
  sum((y_test - mean(y_test))^2)
r2_test
```

    [1] 0.8999787

The adjusted R squared between true and predicted firearm mortality
rates is about 0.899. This illustrates that the model is effective at
predicting firearm mortality, though more model evaluations on a variety
of datasets should be conducted.

Limitations: A greater sample size is needed to assess the association
between the annual mean firearm mortality rate and legislative changes.
A larger number of covariates (possibly confounders) can also be
explored to adjust for and find other significant relationships. Despite
the great predictive ability shown by the TabICL model, the model’s
structure makes it rather difficult to interpret and possible to
overfit. Other statistical regression and machine learning approaches
can be implemented to compare and improve the prediction results.

------------------------------------------------------------------------

AI use: The AI model used is the OpenAI GPT-6 Luna in the Harvard
Sandbox. Prompts: how to fix the following code (needed to add “wb” to
indicate binary mode for Windows computer). I got this error: text Error
in utils::unzip(zip_path, list = TRUE) : error -103 with zipfile in
unzGetCurrentFileInfo “can you help debug this: Warning: package
‘readxl’ is in use and will not be installed” “why does this path not
exist: cdcmort \<-
readxl::read_xlsx(“D:/finalproject/vignettes/firearm_mortality_by_state”)”
(this is a CSV, not xslx, and should not read data like this anyway). if
I have a vector that is the weight of each state, and I have another
vector that is the death rate of each state, how can I calculated the
weighted average death rate? (did not make use of this). how can I make
this one vector with multiple elements:
as.vector(unique(cdcmort\$YEAR))” (this is already a vector). what about
the following, why does it say they have different lengths:
as.vector(meanmort\[2\])” (for this and below, need to use
meanmort\[\[2\]\] to obtain a vector, otherwise get a dataframe). which
function in R should I use if I want a bar graph with x and y specified
by me” (learned that I should use barplot). how to fix this error” —
with a screenshot showing this code (did not make use of this). how to
fix this code:” — with a screenshot showing: r plot(top_murd,
names.arg=top_state, xlab=“State”, ylab=“Murder Rate”, ylim=c(0,20),
type=“b”). why are these line segements” — with a screenshot showing: r
plot(top_state, top_murd, xlab=“State”, ylab=“Murder Rate”,
ylim=c(0,20), type=“b”) (did not make use of this). the U.S. has 50
states and 1 special district of DC? (yes). I have the death rates of
different years in my dataset (numerical), this is considered as
continuous data? (yes). what is wrong with this code: r library(ggplot2)
meanmort \<- (cdcmort \|\> mutate(Population=Deaths./Death.Rate) \|\>
group_by(YEAR) \|\> summarise(sum(Deaths.)/sum(Population))) meanmort
(did not make use of this). Why the original group_by()/count() code did
not work as expected (should have removed the quotation marks, otherwise
looking for that specific character). How to solve the insufficient
sample size issue of having only 10 annual observations (learned that I
can use state-year combinations). Asked the chatbot to check my code for
state–year legislation counts and CDC firearm-mortality. How to include
zero-count state-years (learned about using the complete() function),
which function should I use to rename columns (learned about using the
rename function, with new name on the left). Whether one CDC mortality
record per state-year makes association analysis reasonable (yes).
Whether my use of regression methods are appropriate in this context
(mostly yes). How can I resolve the discrepancies between the
significant results in a simple regression but nonsignificant results in
a fixed-effects model (the adjustments can make sense, though I did not
fully agree with the chatbot’s answer). Given the nonsignificant
predictors, should I make any changes to my approaches (learned that the
insignificant results are just as valuable, so I kept and reported them
in the above). Can you provide some guidance on using TabICL in R. How
to fix KeyError: 0 (learned that I needed to convert some variables to a
Python like form to run TabICL). Which firearm type—handgun or long
gun—is more dangerous / related to mortality (chose to use the counts
for handguns).
