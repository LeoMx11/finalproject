# RAND Active Gun Legislation Analysis

## RAND Active Gun Legislation Analysis

### Guiding Question

Does the number of active permissive vs restrictive gun laws have a
predictive effect on increased or decreased murder rate in a state?

### Previous Literature

I did a brief dive into what the literature says about this problem and
found the article ([Jehan et al. 2018](#ref-jehan2018burden)), which
studied the impact of a state having strict firearm regulations on its
firearm injury and mortality rates. It found that states with the strict
regulations overall had lower firearm injury and mortality rates,
something that I would have expected. My analysis is slightly different
in that it is only centered around the counts of permissive and
restrictive gun laws; obviously there could be a situation where a state
with one very strict restrictive law should really be looked at as more
strict than a state with 10 soft restrictive laws, but this isn’t
possible with our dataset, and is certainly a limitation of my analysis.

### Setting up our data

The difficult part about this project is that we only have enaction and
supercession dates for each legislation, so we have to significantly
modify the current data to get to a workable model.

The supplementary data we are using comes from ([Centers for Disease
Control and Prevention, National Center for Health Statistics,
n.d.](#ref-cdc_cmf)): compressed mortality data 1968-2016.

``` r

library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r

library(tidyverse)
```

    ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ✔ forcats   1.0.1     ✔ readr     2.2.0
    ✔ ggplot2   4.0.4     ✔ stringr   1.6.0
    ✔ lubridate 1.9.5     ✔ tibble    3.3.1
    ✔ purrr     1.2.2     ✔ tidyr     1.3.2

    ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ✖ dplyr::filter() masks stats::filter()
    ✖ dplyr::lag()    masks stats::lag()
    ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r

library(readxl)
download.file("https://tinyurl.com/randgunlaw", (tf <- tempfile()))
lawdat = read_xlsx(tf, 2)
```

``` r

murd1 = read.csv("../data/1968-1978.csv")
murd2 = read.csv("../data/1979-1998.csv")
murd3 = read.csv("../data/1999-2016.csv")
```

``` r

head(murd1)
```

      Notes   State State.Code Year Year.Code Deaths Population Crude.Rate
    1       Alabama          1 1968      1968    312    3389630        9.2
    2       Alabama          1 1969      1969    318    3420646        9.3
    3       Alabama          1 1970      1970    311    3450966        9.0
    4       Alabama          1 1971      1971    359    3503319       10.2
    5       Alabama          1 1972      1972    382    3541028       10.8
    6       Alabama          1 1973      1973    386    3579861       10.8
      Age.Adjusted.Rate
    1              10.5
    2              10.4
    3              10.1
    4              11.8
    5              11.9
    6              12.1

``` r

head(murd2)
```

      Notes   State State.Code Year Year.Code Deaths Population Crude.Rate
    1       Alabama          1 1979      1979    377    3873403        9.7
    2       Alabama          1 1980      1980    457    3898117       11.7
    3       Alabama          1 1981      1981    385    3920097        9.8
    4       Alabama          1 1982      1982    360    3925924        9.2
    5       Alabama          1 1983      1983    268    3933838        6.8
    6       Alabama          1 1984      1984    290    3952400        7.3
      Age.Adjusted.Rate
    1              10.1
    2              12.2
    3              10.2
    4               9.4
    5               6.8
    6               7.5

``` r

head(murd3)
```

      Notes   State State.Code Year Year.Code Deaths Population Crude.Rate
    1       Alabama          1 1999      1999    293    4430141        6.6
    2       Alabama          1 2000      2000    294    4447100        6.6
    3       Alabama          1 2001      2001    302    4467634        6.8
    4       Alabama          1 2002      2002    292    4480089        6.5
    5       Alabama          1 2003      2003    322    4503491        7.2
    6       Alabama          1 2004      2004    262    4530729        5.8
      Age.Adjusted.Rate
    1               6.6
    2               6.6
    3               6.8
    4               6.5
    5               7.2
    6               5.9

``` r

murd = rbind(murd1,murd2,murd3)
head(murd,20)
```

       Notes   State State.Code Year Year.Code Deaths Population       Crude.Rate
    1        Alabama          1 1968      1968    312    3389630              9.2
    2        Alabama          1 1969      1969    318    3420646              9.3
    3        Alabama          1 1970      1970    311    3450966              9.0
    4        Alabama          1 1971      1971    359    3503319             10.2
    5        Alabama          1 1972      1972    382    3541028             10.8
    6        Alabama          1 1973      1973    386    3579861             10.8
    7        Alabama          1 1974      1974    436    3627380             12.0
    8        Alabama          1 1975      1975    459    3679228             12.5
    9        Alabama          1 1976      1976    404    3737368             10.8
    10       Alabama          1 1977      1977    406    3787228             10.7
    11       Alabama          1 1978      1978    377    3836401              9.8
    12 Total Alabama          1   NA        NA   4150   39553055             10.5
    13        Alaska          2 1968      1968     19     288511 6.6 (Unreliable)
    14        Alaska          2 1969      1969     16     296304 5.4 (Unreliable)
    15        Alaska          2 1970      1970     17     303679 5.6 (Unreliable)
    16        Alaska          2 1971      1971     15     317012 4.7 (Unreliable)
    17        Alaska          2 1972      1972     22     326586              6.7
    18        Alaska          2 1973      1973     18     332940 5.4 (Unreliable)
    19        Alaska          2 1974      1974     23     344834              6.7
    20        Alaska          2 1975      1975     19     371084 5.1 (Unreliable)
       Age.Adjusted.Rate
    1               10.5
    2               10.4
    3               10.1
    4               11.8
    5               11.9
    6               12.1
    7               13.2
    8               13.8
    9               11.8
    10              11.7
    11              10.2
    12              11.6
    13  7.9 (Unreliable)
    14  6.0 (Unreliable)
    15  7.2 (Unreliable)
    16  5.3 (Unreliable)
    17               6.4
    18  6.0 (Unreliable)
    19               7.5
    20  4.5 (Unreliable)

We see that the total over each dataset’s time period is also shown,
which is useless to us, so I will filter out rows with no year.

``` r

murd = murd |> filter(!is.na(Year))
```

``` r

head(lawdat,20)
```

    # A tibble: 20 × 23
       `Law ID` State  `State Postal Abbreviation` `FIPS Code` `Law Class (num)`
       <chr>    <chr>  <chr>                       <chr>       <chr>
     1 AK1002   Alaska AK                          02          2
     2 AK1003   Alaska AK                          02          2
     3 AK1004   Alaska AK                          02          2
     4 AK1005   Alaska AK                          02          3
     5 AK1006   Alaska AK                          02          3
     6 AK1009   Alaska AK                          02          7
     7 AK1011   Alaska AK                          02          7
     8 AK1015   Alaska AK                          02          7
     9 AK1016   Alaska AK                          02          7
    10 AK1023   Alaska AK                          02          10
    11 AK1030   Alaska AK                          02          1
    12 AK1031   Alaska AK                          02          1
    13 AK1040   Alaska AK                          02          3
    14 AK1041   Alaska AK                          02          9
    15 AK1042   Alaska AK                          02          9
    16 AK1044   Alaska AK                          02          14
    17 AK1047   Alaska AK                          02          19
    18 AK1050   Alaska AK                          02          3
    19 AK1051   Alaska AK                          02          6
    20 AK1053   Alaska AK                          02          6
    # ℹ 18 more variables: `Law Class` <chr>, `Law Class Subtype` <chr>,
    #   `Handguns or Long Guns` <chr>, Effect <chr>, `Type of Change` <chr>,
    #   `Effective Date Note` <chr>, `Effective Date Year` <dbl>,
    #   `Effective Date Month` <dbl>, `Effective Date Day` <dbl>,
    #   `Statutory Citation` <chr>, Content <chr>, `Supersession Date Year` <dbl>,
    #   `Supersession Date Month` <dbl>, `Supersession Date Day` <dbl>,
    #   `Age for Minimum Age Laws` <dbl>, …

There are some observations in lawdat where it says “Not sure about
year” and they impute 1900. This is a very small percentage of the data,
and I don’t feel the need to filter these out because they seem
obviously archaic in their descriptions so in all likelihood they were
enacted before 1968 and thus will not affect our analyses.

Now comes the difficult part: summing over all previous years to get how
many permissive and restrictive laws were active in that state during
each year.

``` r

states = murd |> distinct(State)
```

``` r

lawdatFinal = data.frame()

for(year in seq(1968,2016)){
  lawdatpermissivepassed = lawdat |> filter(`Effective Date Year` < year, Effect=="Permissive") |> count(State)
  lawdatpermissivereplaced = lawdat |> filter(`Supersession Date Year` < year, Effect=="Permissive") |> count(State)
  
  lawdatrestrictivepassed = lawdat |> filter(`Effective Date Year` < year, Effect=="Restrictive") |> count(State)
  lawdatrestrictivereplaced = lawdat |> filter(`Supersession Date Year` < year, Effect=="Restrictive") |> count(State)
  
  lawdatpermissiveactive = left_join(lawdatpermissivepassed, lawdatpermissivereplaced, by=join_by(State==State))
  
  lawdatpermissiveactive[is.na(lawdatpermissiveactive)] = 0
  
  lawdatpermissiveactive = lawdatpermissiveactive |> mutate(PermissiveActive=n.x-n.y) |> select(State,PermissiveActive)
  
  lawdatrestrictiveactive = left_join(lawdatrestrictivepassed, lawdatrestrictivereplaced, by=join_by(State==State))
  
  lawdatrestrictiveactive[is.na(lawdatrestrictiveactive)] = 0
  
  lawdatrestrictiveactive = lawdatrestrictiveactive |> mutate(RestrictiveActive=n.x-n.y) |> select(State,RestrictiveActive)
  
  lawdattotal = left_join(lawdatpermissiveactive, lawdatrestrictiveactive, by=join_by(State==State)) |> mutate(Year=year)
  
  lawdattotal[is.na(lawdattotal)] = 0
  
  lawdatFinal = rbind(lawdatFinal,lawdattotal)
  
}
```

I spot-checked this, and it seems to match with the underlying data. Now
let’s combine with the known murder counts in the states:

``` r

lawdatFull = left_join(lawdatFinal,murd,by=join_by(State==State,Year==Year))
head(lawdatFull,20)
```

    # A tibble: 20 × 11
       State     PermissiveActive RestrictiveActive  Year Notes State.Code Year.Code
       <chr>                <int>             <int> <int> <chr>      <int>     <int>
     1 Alabama                  1                 4  1968 ""             1      1968
     2 Alaska                   1                 0  1968 ""             2      1968
     3 Arizona                  1                 2  1968 ""             4      1968
     4 Arkansas                 1                 1  1968 ""             5      1968
     5 Californ…                3                 7  1968 ""             6      1968
     6 Colorado                 1                 0  1968 ""             8      1968
     7 Connecti…                3                 4  1968 ""             9      1968
     8 Delaware                 2                 2  1968 ""            10      1968
     9 District…                2                 5  1968 ""            11      1968
    10 Florida                  1                 2  1968 ""            12      1968
    11 Georgia                  1                 3  1968 ""            13      1968
    12 Hawaii                   4                13  1968 ""            15      1968
    13 Idaho                    2                 0  1968 ""            16      1968
    14 Illinois                 1                 4  1968 ""            17      1968
    15 Indiana                  1                 1  1968 ""            18      1968
    16 Iowa                     2                 0  1968 ""            19      1968
    17 Kansas                   1                 0  1968 ""            20      1968
    18 Kentucky                 1                 3  1968 ""            21      1968
    19 Louisiana                1                 3  1968 ""            22      1968
    20 Maine                    2                 0  1968 ""            23      1968
    # ℹ 4 more variables: Deaths <int>, Population <dbl>, Crude.Rate <chr>,
    #   Age.Adjusted.Rate <chr>

In our final dataset, there are some “Unreliable estimates” which are
for states with smaller populations. I will perform my analysis both
including and excluding these data points and see if they change
anything. Also, there are many states for which there are many NA rows
for some years:

``` r

lawdatFull = na.omit(lawdatFull)
table(na.omit(lawdatFull)$State)
```

                 Alabama               Alaska              Arizona
                      49                   49                   49
                Arkansas           California             Colorado
                      49                   49                   49
             Connecticut             Delaware District of Columbia
                      49                   48                   49
                 Florida              Georgia               Hawaii
                      49                   49                   36
                   Idaho             Illinois              Indiana
                      49                   49                   49
                    Iowa               Kansas             Kentucky
                      49                   49                   49
               Louisiana                Maine             Maryland
                      49                   43                   49
           Massachusetts             Michigan            Minnesota
                      49                   49                   49
             Mississippi             Missouri              Montana
                      49                   49                   48
                Nebraska               Nevada        New Hampshire
                      49                   49                   33
              New Jersey           New Mexico             New York
                      49                   49                   49
          North Carolina         North Dakota                 Ohio
                      49                   26                   49
                Oklahoma               Oregon         Pennsylvania
                      49                   49                   49
            Rhode Island       South Carolina         South Dakota
                      49                   49                   27
               Tennessee                Texas                 Utah
                      49                   49                   49
                 Vermont             Virginia           Washington
                      25                   49                   49
           West Virginia            Wisconsin              Wyoming
                      49                   49                   32 

However the lowest count we have is 25 which is still good enough I
would say. I’ll now create two different datasets with and without
unreliable estimates:

``` r

lawdatFull_reliable = lawdatFull |> filter(!grepl("Unreliable",Age.Adjusted.Rate)) |> 
  mutate(Age.Adjusted.Rate = as.numeric(Age.Adjusted.Rate))
lawdatFull_unreliable = lawdatFull |> 
  mutate(Age.Adjusted.Rate = as.numeric(str_split_i(Age.Adjusted.Rate," ",1)))
```

### Analysis

And now to fit our linear model to see if gun laws active alone are
statistically significant to predict age-adjusted murder rate per
100,000:

``` r

model1.reli = lm(Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive, data=lawdatFull_reliable)

summary(model1.reli)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive,
        data = lawdatFull_reliable)

    Residuals:
       Min     1Q Median     3Q    Max
    -5.168 -2.554 -0.647  1.465 42.728

    Coefficients:
                      Estimate Std. Error t value Pr(>|t|)
    (Intercept)        6.48563    0.19147  33.873  < 2e-16 ***
    PermissiveActive  -0.41923    0.05339  -7.852 6.54e-15 ***
    RestrictiveActive  0.01633    0.01026   1.591    0.112
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 4.052 on 2048 degrees of freedom
    Multiple R-squared:  0.02971,   Adjusted R-squared:  0.02877
    F-statistic: 31.36 on 2 and 2048 DF,  p-value: 3.852e-14

Surprisingly, for each *permissive* gun law, if we don’t account for
anything other than the active regulations, we actually see that
homicide by firearm rate drops by 0.42.

``` r

model1.unreli = lm(Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive, data=lawdatFull_unreliable)

summary(model1.unreli)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive,
        data = lawdatFull_unreliable)

    Residuals:
       Min     1Q Median     3Q    Max
    -5.395 -2.633 -0.655  1.545 42.867

    Coefficients:
                       Estimate Std. Error t value Pr(>|t|)
    (Intercept)        5.784970   0.174683  33.117  < 2e-16 ***
    PermissiveActive  -0.429163   0.050490  -8.500  < 2e-16 ***
    RestrictiveActive  0.038702   0.009504   4.072 4.81e-05 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.979 on 2373 degrees of freedom
    Multiple R-squared:  0.03008,   Adjusted R-squared:  0.02926
    F-statistic: 36.79 on 2 and 2373 DF,  p-value: < 2.2e-16

Here, when including the unreliable rates, we see that permissive laws
are still associated with a decrease in gun homicide rates, while
restrictive ones are significantly associated with an *increase* in
homicide rates.

This is all very surprising, but I have an inkling that adjusting for
some other covariates may change this a bit.

``` r

model2.reli = lm(Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive + I(Year-1990) + I(Year-1990)*PermissiveActive + I(Year-1990)*RestrictiveActive, data=lawdatFull_reliable)

summary(model2.reli)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive +
        I(Year - 1990) + I(Year - 1990) * PermissiveActive + I(Year -
        1990) * RestrictiveActive, data = lawdatFull_reliable)

    Residuals:
       Min     1Q Median     3Q    Max
    -7.396 -2.425 -0.427  1.319 41.702

    Coefficients:
                                       Estimate Std. Error t value Pr(>|t|)
    (Intercept)                       5.5971803  0.2548096  21.966  < 2e-16 ***
    PermissiveActive                 -0.4321323  0.0771250  -5.603 2.39e-08 ***
    RestrictiveActive                 0.1093932  0.0143608   7.617 3.93e-14 ***
    I(Year - 1990)                   -0.0929265  0.0161858  -5.741 1.08e-08 ***
    PermissiveActive:I(Year - 1990)   0.0235997  0.0043401   5.438 6.05e-08 ***
    RestrictiveActive:I(Year - 1990) -0.0043887  0.0008896  -4.933 8.75e-07 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.968 on 2045 degrees of freedom
    Multiple R-squared:  0.07123,   Adjusted R-squared:  0.06896
    F-statistic: 31.37 on 5 and 2045 DF,  p-value: < 2.2e-16

``` r

model2.unreli = lm(Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive + I(Year-1990) + I(Year-1990)*PermissiveActive + I(Year-1990)*RestrictiveActive, data=lawdatFull_unreliable)

summary(model2.unreli)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive +
        I(Year - 1990) + I(Year - 1990) * PermissiveActive + I(Year -
        1990) * RestrictiveActive, data = lawdatFull_unreliable)

    Residuals:
       Min     1Q Median     3Q    Max
    -7.488 -2.476 -0.546  1.389 41.662

    Coefficients:
                                       Estimate Std. Error t value Pr(>|t|)
    (Intercept)                       5.1465330  0.2299403  22.382  < 2e-16 ***
    PermissiveActive                 -0.5378740  0.0701993  -7.662 2.65e-14 ***
    RestrictiveActive                 0.1389199  0.0132066  10.519  < 2e-16 ***
    I(Year - 1990)                   -0.0934209  0.0148058  -6.310 3.32e-10 ***
    PermissiveActive:I(Year - 1990)   0.0301277  0.0040303   7.475 1.08e-13 ***
    RestrictiveActive:I(Year - 1990) -0.0057037  0.0008282  -6.887 7.27e-12 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.883 on 2370 degrees of freedom
    Multiple R-squared:  0.07772,   Adjusted R-squared:  0.07578
    F-statistic: 39.94 on 5 and 2370 DF,  p-value: < 2.2e-16

When we account for the year and its interaction with the reforms
passed, we still do see that overall, permissive restrictions decrease
gun homicide rates, restrictive ones increase the rate, but for each
year that passes, permissive reforms do less good and restrictive
reforms are less bad. However, there are some more things to try before
jumping to any conclusions.

First, I think a decade(ish) coding of Year might be more reliable than
continuous Year:

``` r

lawdatFull_reliable = lawdatFull_reliable |> 
  mutate(YearBlock = 
           ifelse(Year < 1976,"1968-1975",
                  ifelse(Year < 1986, "1976-1985",
                         ifelse(Year < 1996, "1986-1995",
                                ifelse(Year < 2006, "1996-2005","2006-2016")))))

lawdatFull_unreliable = lawdatFull_unreliable |> 
  mutate(YearBlock = 
           ifelse(Year < 1976,"1968-1975",
                  ifelse(Year < 1986, "1976-1985",
                         ifelse(Year < 1996, "1986-1995",
                                ifelse(Year < 2006, "1996-2005","2006-2016")))))
```

``` r

model2.reli = lm(Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive + YearBlock + YearBlock*PermissiveActive + YearBlock*RestrictiveActive, data=lawdatFull_reliable)

summary(model2.reli)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive +
        YearBlock + YearBlock * PermissiveActive + YearBlock * RestrictiveActive,
        data = lawdatFull_reliable)

    Residuals:
        Min      1Q  Median      3Q     Max
    -10.147  -2.337  -0.396   1.336  38.389

    Coefficients:
                                         Estimate Std. Error t value Pr(>|t|)
    (Intercept)                           8.07939    0.47473  17.019  < 2e-16 ***
    PermissiveActive                     -1.00235    0.28172  -3.558 0.000382 ***
    RestrictiveActive                     0.07976    0.05430   1.469 0.142056
    YearBlock1976-1985                   -1.92846    0.64799  -2.976 0.002954 **
    YearBlock1986-1995                   -3.27124    0.67857  -4.821 1.54e-06 ***
    YearBlock1996-2005                   -4.07071    0.86458  -4.708 2.67e-06 ***
    YearBlock2006-2016                   -4.15024    0.90668  -4.577 4.99e-06 ***
    PermissiveActive:YearBlock1976-1985   0.59387    0.33276   1.785 0.074462 .
    PermissiveActive:YearBlock1986-1995   0.66678    0.31842   2.094 0.036380 *
    PermissiveActive:YearBlock1996-2005   0.77373    0.30646   2.525 0.011654 *
    PermissiveActive:YearBlock2006-2016   1.08230    0.30301   3.572 0.000363 ***
    RestrictiveActive:YearBlock1976-1985 -0.01316    0.06371  -0.207 0.836318
    RestrictiveActive:YearBlock1986-1995  0.16154    0.06043   2.673 0.007577 **
    RestrictiveActive:YearBlock1996-2005  0.00518    0.05983   0.087 0.931024
    RestrictiveActive:YearBlock2006-2016 -0.08328    0.05848  -1.424 0.154556
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.918 on 2036 degrees of freedom
    Multiple R-squared:  0.09821,   Adjusted R-squared:  0.09201
    F-statistic: 15.84 on 14 and 2036 DF,  p-value: < 2.2e-16

``` r

model2.unreli = lm(Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive + YearBlock + YearBlock*PermissiveActive + YearBlock*RestrictiveActive, data=lawdatFull_unreliable)

summary(model2.unreli)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ PermissiveActive + RestrictiveActive +
        YearBlock + YearBlock * PermissiveActive + YearBlock * RestrictiveActive,
        data = lawdatFull_unreliable)

    Residuals:
        Min      1Q  Median      3Q     Max
    -10.228  -2.387  -0.503   1.422  38.286

    Coefficients:
                                         Estimate Std. Error t value Pr(>|t|)
    (Intercept)                           7.73178    0.42877  18.033  < 2e-16 ***
    PermissiveActive                     -1.49468    0.25082  -5.959 2.92e-09 ***
    RestrictiveActive                     0.19816    0.04936   4.014 6.15e-05 ***
    YearBlock1976-1985                   -2.07515    0.58019  -3.577 0.000355 ***
    YearBlock1986-1995                   -2.93057    0.60382  -4.853 1.29e-06 ***
    YearBlock1996-2005                   -4.02381    0.80141  -5.021 5.53e-07 ***
    YearBlock2006-2016                   -4.81283    0.82908  -5.805 7.30e-09 ***
    PermissiveActive:YearBlock1976-1985   0.94585    0.29768   3.177 0.001505 **
    PermissiveActive:YearBlock1986-1995   0.96307    0.28293   3.404 0.000675 ***
    PermissiveActive:YearBlock1996-2005   1.29078    0.27667   4.665 3.25e-06 ***
    PermissiveActive:YearBlock2006-2016   1.64309    0.27256   6.028 1.92e-09 ***
    RestrictiveActive:YearBlock1976-1985 -0.08970    0.05837  -1.537 0.124509
    RestrictiveActive:YearBlock1986-1995  0.06245    0.05518   1.132 0.257878
    RestrictiveActive:YearBlock1996-2005 -0.11717    0.05447  -2.151 0.031565 *
    RestrictiveActive:YearBlock2006-2016 -0.18147    0.05324  -3.409 0.000664 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.84 on 2361 degrees of freedom
    Multiple R-squared:  0.1014,    Adjusted R-squared:  0.09606
    F-statistic: 19.03 on 14 and 2361 DF,  p-value: < 2.2e-16

A number of things of note here: first, as a human being, it is great to
see that as the decades pass, the average murder rate of states is
steadily declining. Second, in our modern era, if we look at the
reliably sourced rates, it is now the case that the more permissive gun
legislation, the higher the rate (though not by much), and the more
restrictive gun legislation, the lower the rate (though not by much). I
also want to try and code in the ratio of permissive to restrictive
instead of this additive form, as currently a state with 2 permissive
and 1 restrictive is looked at the same as 32 permissive and 31
restrictive. I will code in any 0’s as 0.5 to still allow a large effect
while being able to take the fraction, and I will take the log of the
ratio since otherwise all values would be positive regardless. Also, the
conclusions between reliable and unreliable have been mostly concurrent
thus far, so I will just go with the reliable dataset for cleaner
analysis:

``` r

lawdatFull_reliable$RestrictiveActive[lawdatFull_reliable$RestrictiveActive==0] = 0.5
lawdatFull_reliable$PermissiveActive[lawdatFull_reliable$PermissiveActive==0] = 0.5

lawdatRatio = lawdatFull_reliable |> mutate(log2.P.R.Ratio =log2(PermissiveActive/RestrictiveActive))
```

``` r

model3 = lm(Age.Adjusted.Rate ~ log2.P.R.Ratio + YearBlock + YearBlock*log2.P.R.Ratio, data=lawdatRatio)

summary(model3)
```

    Call:
    lm(formula = Age.Adjusted.Rate ~ log2.P.R.Ratio + YearBlock +
        YearBlock * log2.P.R.Ratio, data = lawdatRatio)

    Residuals:
       Min     1Q Median     3Q    Max
    -6.959 -2.396 -0.441  1.327 41.267

    Coefficients:
                                      Estimate Std. Error t value Pr(>|t|)
    (Intercept)                         6.0158     0.2502  24.043  < 2e-16 ***
    log2.P.R.Ratio                     -0.8654     0.1566  -5.526 3.69e-08 ***
    YearBlock1976-1985                 -0.5055     0.3325  -1.521  0.12852
    YearBlock1986-1995                 -0.8976     0.3494  -2.569  0.01026 *
    YearBlock1996-2005                 -2.7522     0.5589  -4.925 9.14e-07 ***
    YearBlock2006-2016                 -1.3839     0.4496  -3.078  0.00211 **
    log2.P.R.Ratio:YearBlock1976-1985   0.7369     0.2020   3.649  0.00027 ***
    log2.P.R.Ratio:YearBlock1986-1995   0.2129     0.2031   1.048  0.29476
    log2.P.R.Ratio:YearBlock1996-2005   0.2493     0.2606   0.957  0.33888
    log2.P.R.Ratio:YearBlock2006-2016   1.0790     0.2378   4.538 6.02e-06 ***
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    Residual standard error: 3.965 on 2041 degrees of freedom
    Multiple R-squared:  0.07445,   Adjusted R-squared:  0.07037
    F-statistic: 18.24 on 9 and 2041 DF,  p-value: < 2.2e-16

I think finally we have reached a sensible point of analysis, so let’s
draw some conclusions here

### Conclusion

After adjusting for the “decade” in which the data was taken from, in
our most modern available data (2006-2016), states with more restrictive
legislation than permissive had lower gun homicide than those with more
restrictive than permissive. Specifically, for each doubling of
permissive/restrictive ratio, we expect an increase of 0.114 gun
homicides per 100,000 population. This was in fact the only decade in
which this is true, suggesting that firearm policies have been more
effective in lowering gun homicide rate in recent times.

This finding is echoed by the literature review paper ([Greenberg et al.
2024](#ref-greenberg2024how)), which also found that restrictive gun
legislation was found to lower firearm mortality rates
*internationally*. It was encouraging to see further confirmation of my
findings in a global setting and proves that countries should make more
efforts toward sensible gun reform to lower firearm casualties. I would
again reiterate that a huge limitation of this analysis is the fact that
these are only legislation counts, and the severity of the restrictions
is not taken into account at all. A future avenue of improvement of this
analysis may be a prediction model that reads the text of each piece of
legislation and categorizes it into how strict it is on a relative
scale, which would bring more information into the analysis and make
findings more robust.

Works Mentioned:

Greenberg, Brianna et al. “How firearm legislation impacts firearm
mortality internationally: A scoping review.” Health policy OPEN vol. 7
100127. 17\
Aug. 2024, doi:10.1016/j.hpopen.2024.100127

Jehan, Faisal et al. “The burden of firearm violence in the United
States: stricter laws result in safer states.” Journal of injury &
violence research vol. 10,1 (2018): 11-16. doi:10.5249/jivr.v10i1.951

Centers for Disease Control and Prevention, National Center for Health
Statistics. n.d. *Compressed Mortality File: Years 1968–1978 with ICD-8
Codes, 1979–1998 with ICD-9 Codes, and 1999–2016 with ICD-10 Codes*. CDC
WONDER. <https://wonder.cdc.gov/wonder/help/cmf.html>.

Greenberg, Brianna, Alexandria Bennett, Asad Naveed, et al. 2024. “How
Firearm Legislation Impacts Firearm Mortality Internationally: A Scoping
Review.” *Health Policy OPEN* 7: 100127.
<https://doi.org/10.1016/j.hpopen.2024.100127>.

Jehan, Faisal, Viraj Pandit, Terence O’Keeffe, et al. 2018. “The Burden
of Firearm Violence in the United States: Stricter Laws Result in Safer
States.” *Journal of Injury & Violence Research* 10 (1): 11–16.
<https://doi.org/10.5249/jivr.v10i1.951>.
