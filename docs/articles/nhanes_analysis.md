# NHANES Analysis

## NHANES SleepTrouble Analysis

### Guiding Question

Can we predict whether or not patients will report having trouble
sleeping using their available cardiovascular health data, and does that
prediction model differ at all between age categories?

This is an essential question as previous literature has found that
self-reported sleep troubles it itself an independent predictor of
all-cause mortality (([Hou et al. 2023](#ref-Hou2023))). Being able to
predict sleep troubles then allows for new risk categories to be
formulated that could help identify populations for intervention.

The population will be all those present in the NHANES dataset with
available data on blood pressure (continuous) and trouble sleeping
(self-reported, yes/no coding).

I will adjust for age (I will try this as a continuous variable and
categorical), sex, and perhaps other health covariates along the way if
they are deemed necessary.

### Previous literature

One paper, ([Al Haddad et al. 2023](#ref-alhaddad2023association)), did
a comprehensive literature review on the raltionship between sleep
troubles and blood pressure statistics, and found that all sorts of
sleep troubles (i.e. insomnia, narcolepsy, short sleep, long sleep,
etc.) were all positively correlated with bloos pressure variation.
Obviously this is looking at blood pressure variation and not simply the
nominal amount, but it is reassuring that a link has been established
between the two, and so I will investigate whether the nominal amount
(aadjusting for appropriate covariates) also has a correlation with
sleep troubles (self reported).

### Exploratory Data Analysis

#### Missing Data

``` r

library(NHANES)
library(dplyr)
```

    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r

library(ggplot2)
```

First, I want to characterize the missingnesses of our central variables
(BPSysAve, BPDiaAve, SleepTrouble)

``` r

dat = NHANES

missingSleep = dat |> filter(is.na(SleepTrouble))

notMissingSleep = dat |> filter(!is.na(SleepTrouble))

ggplot(missingSleep) + geom_histogram(aes(Age), binwidth = 1)
```

![](nhanes_analysis_files/figure-html/unnamed-chunk-2-1.png)

``` r

ggplot(notMissingSleep) + geom_histogram(aes(Age), binwidth = 1)
```

![](nhanes_analysis_files/figure-html/unnamed-chunk-2-2.png)

First, I notice an unexpected large bar for Age==80. This has a simple
explanation and will be dealt with later, since it is also missing data
itself.

We also see clearly that people 15 and under are entirely excluded from
being asked about sleep troubles, so we will not be including them in
our data. I noticed that there was one or two 16-year-olds in the NA
column, even though there are many 16-year-olds in the non-NA column; I
want to check that this was actually because of age or what else was
missing with these data points.

``` r

missingSleep |> filter(Age==16)
```

         ID SurveyYr  Sex SexOrientation Age AgeDecade AgeMonths Race1 Race3
    1 70029  2011_12 male           <NA>  16     10-19        NA Black Black
      Education MaritalStatus HHIncome HHIncomeMid Poverty HomeRooms HomeOwn Work
    1      <NA>          <NA>     <NA>          NA      NA         5     Own <NA>
      Weight Length HeadCirc Height  BMI BMICatUnder20yrs   BMI_WHO Pulse BPSysAve
    1  115.7     NA       NA  175.6 37.5            Obese 30.0_plus    66      136
      BPDiaAve BPSys1 BPDia1 BPSys2 BPDia2 BPSys3 BPDia3 Testosterone DirectChol
    1       48    140     52    134     42    138     54       360.06       1.11
      TotChol UrineVol1 UrineFlow1 UrineVol2 UrineFlow2 Diabetes DiabetesAge
    1    4.09       423      2.074        NA         NA       No          NA
      HealthGen DaysPhysHlthBad DaysMentHlthBad LittleInterest Depressed
    1      Fair               0               1           <NA>      <NA>
      nPregnancies nBabies Age1stBaby SleepHrsNight SleepTrouble PhysActive
    1           NA      NA         NA            NA         <NA>       <NA>
      PhysActiveDays TVHrsDay CompHrsDay TVHrsDayChild CompHrsDayChild
    1              2     <NA>       <NA>            NA              NA
      Alcohol12PlusYr AlcoholDay AlcoholYear SmokeNow Smoke100 Smoke100n SmokeAge
    1            <NA>         NA          NA     <NA>     <NA>      <NA>       NA
      Marijuana AgeFirstMarij RegularMarij AgeRegMarij HardDrugs SexEver SexAge
    1      <NA>            NA         <NA>          NA      <NA>    <NA>     NA
      SexNumPartnLife SexNumPartYear SameSex PregnantNow Gender
    1              NA             NA    <NA>        <NA>   male

It just seems that this was one observation left out, maybe they had
just turned 16 and it was decided that the data would not be included.

Now, I know that the reason for the massive bump in members of 80 years
of age is due to PII issues. Since not many people live to 90+ years, it
is actually fairly easy to find out who is who if that were to show up
in a dataset. For the purposes of this project, I think trying to impute
age above 80 or continue with the analysis with the data as-is is out of
the question as it would certainly affect the validity to some extent. I
do this because if the age was just left as NA for those 80+, I
certainly wouldnt be comfortable just imputing 80 for all of the values.
For this reason, they will also be filtered out, so my analysis will be
for those aged 16-79.

Now I will filter out all missing data for our SleepTrouble variable (we
know that it is missing not at random, but if we simply change our
research question to analyzing those 16 and older, we have no missing
data in this column), as well as those aged 80+ as I consider that to be
missing data on that front as well. Now let’s see what’s missing in the
other variables of interest:

``` r

dat = dat |> filter(!is.na(SleepTrouble) & Age!=80)

missingSys = dat |> filter(is.na(BPSysAve))

missingDia = dat |> filter(is.na(BPDiaAve))

nrow(missingSys)
```

    [1] 281

``` r

nrow(missingDia)
```

    [1] 281

Seeing that these are the same makes me suspect that they are identical
observations. Let’s check:

``` r

missingSysDia = dat |> filter(is.na(BPSysAve) & is.na(BPDiaAve))

nrow(missingSysDia)
```

    [1] 281

They are indeed the same observations. Now let’s see what characterizes
the missing blood pressure readings:

``` r

ggplot(missingSysDia) + geom_histogram(aes(Age), binwidth = 5)
```

![](nhanes_analysis_files/figure-html/unnamed-chunk-6-1.png)

I want to know if there is any pattern to missingness in our new
filtered data, so I will code in a BPMissing binary variable and run
logistic regression to see if there are any underlying reasons behind
it:

``` r

dat = dat |> mutate(BPMissing = is.na(BPSysAve))
```

``` r

modelMissingBP = glm(BPMissing ~ Age + Gender + SleepTrouble, family="binomial", data=dat)

summary(modelMissingBP)
```

    Call:
    glm(formula = BPMissing ~ Age + Gender + SleepTrouble, family = "binomial",
        data = dat)

    Coefficients:
                     Estimate Std. Error z value Pr(>|z|)
    (Intercept)     -2.631804   0.172165 -15.287  < 2e-16 ***
    Age             -0.007635   0.003692  -2.068   0.0386 *
    Gendermale      -0.494619   0.125464  -3.942 8.07e-05 ***
    SleepTroubleYes -0.271773   0.151046  -1.799   0.0720 .
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 2392.4  on 7438  degrees of freedom
    Residual deviance: 2369.2  on 7435  degrees of freedom
    AIC: 2377.2

    Number of Fisher Scoring iterations: 6

This suggests that both age and gender play a role in missingness. Let’s
see what the %missing looks like for age:

``` r

percMiss = dat |> mutate(percentMiss = sum(BPMissing) / n(), .by=Age) |> select(Age, percentMiss) |> summarise(mean(percentMiss), .by=Age) |> rename(percentMiss = `mean(percentMiss)`) |> arrange(Age)

ggplot(percMiss) + geom_line(aes(Age, percentMiss))
```

![](nhanes_analysis_files/figure-html/unnamed-chunk-9-1.png)

Or a smoother version:

``` r

ggplot(percMiss) + geom_smooth(aes(Age, percentMiss))
```

    `geom_smooth()` using method = 'loess' and formula = 'y ~ x'

![](nhanes_analysis_files/figure-html/unnamed-chunk-10-1.png)

Clearly we have more missing blood pressures for lower ages than higher
but given that the overall missingness is under 5% for all ages, we can
proceed with complete case analysis.

#### Cursory Plots

``` r

ggplot(dat) + geom_boxplot(aes(SleepTrouble,BPSysAve))
```

    Warning: Removed 281 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](nhanes_analysis_files/figure-html/unnamed-chunk-11-1.png)

``` r

ggplot(dat) + geom_boxplot(aes(SleepTrouble,BPDiaAve))
```

    Warning: Removed 281 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](nhanes_analysis_files/figure-html/unnamed-chunk-11-2.png)

On their own it doesn’t appear that either blood pressure statistic has
much to do with sleep trouble, so we may need to add more covariates or
change up our approach.

Now lets see if age is a significant player in sleep trouble:

``` r

ggplot(dat) + geom_boxplot(aes(SleepTrouble,Age))
```

![](nhanes_analysis_files/figure-html/unnamed-chunk-12-1.png)

So older people do generally tend to be more likely to have trouble
sleeping. I also wonder if those with irregular blood pressures *for
their age* might be more likely to have sleep troubles, so lets see what
the BP s age plots look like:

``` r

ggplot(data=dat, aes(x=Age)) + geom_point(aes(y=BPSysAve, color="Systolic")) + geom_point(aes(y=BPDiaAve, color="Diastolic")) + labs(x="Age", color="Blood Pressure")
```

    Warning: Removed 281 rows containing missing values or values outside the scale range
    (`geom_point()`).
    Removed 281 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](nhanes_analysis_files/figure-html/unnamed-chunk-13-1.png)

Quite noisy but it seems like perhaps systolic keeps rising with age
while diastolic has some sort of quadratic effect. I’m also noticing
that some 0 and NA values for blood pressure have snuck by me, so those
obviously need to b removed as they are impossible.

``` r

dat = dat |> filter(BPDiaAve>0, BPSysAve>0)
```

``` r

ggplot(data=dat, aes(x=Age)) + geom_smooth(aes(y=BPSysAve, color="Systolic")) + geom_smooth(aes(y=BPDiaAve, color="Diastolic")) + labs(x="Age", color="Blood Pressure")
```

    `geom_smooth()` using method = 'gam' and formula = 'y ~ s(x, bs = "cs")'
    `geom_smooth()` using method = 'gam' and formula = 'y ~ s(x, bs = "cs")'

![](nhanes_analysis_files/figure-html/unnamed-chunk-15-1.png)

This confirms our earlier suspicion, and so we may need quadratic age
interacting with our blood pressure statistics in the model. Now I want
to look at the blood pressure types individually to see if there is
patterns between yes vs no sleep trouble on blood pressure vs age:

``` r

ggplot(data=dat, aes(x=Age)) + geom_smooth(aes(y=BPSysAve, color=SleepTrouble, group=SleepTrouble))
```

    `geom_smooth()` using method = 'gam' and formula = 'y ~ s(x, bs = "cs")'

![](nhanes_analysis_files/figure-html/unnamed-chunk-16-1.png)

Strange overlapping pattern here, not sure we can do anything with that
just yet.

``` r

ggplot(data=dat, aes(x=Age)) + geom_smooth(aes(y=BPDiaAve, color=SleepTrouble, group=SleepTrouble))
```

    `geom_smooth()` using method = 'gam' and formula = 'y ~ s(x, bs = "cs")'

![](nhanes_analysis_files/figure-html/unnamed-chunk-17-1.png)

Nothing is jumping off the page here, but it does seem as though
generally, those with lower blood pressure scores (both Sys and Dia) at
age 80 do tend to have more sleep trouble than not.

### Modeling Sleep Trouble

#### Confounding

I definitely want to include some possible confounders in the model,
both to see if, after adjusting for them, Blood pressure averages are
predictive of sleeping trouble or simply if any confounder is actually
the driving force (or core association) behind the sleeping troubles.
Some that I definitely want to include are Race3, Work, BMI, Diabetes,
and Smoke100.

I do want to check that we will have enough information here, as many of
these columns may have high missingness:

``` r

colMeans(is.na(dat))
```

                  ID         SurveyYr              Sex   SexOrientation
        0.0000000000     0.0000000000     0.0000000000     0.3340810318
                 Age        AgeDecade        AgeMonths            Race1
        0.0000000000     0.0000000000     0.4951633254     0.0000000000
               Race3        Education    MaritalStatus         HHIncome
        0.5048366746     0.0720594420     0.0707977008     0.0838356933
         HHIncomeMid          Poverty        HomeRooms          HomeOwn
        0.0838356933     0.0737417636     0.0070096733     0.0068694799
                Work           Weight           Length         HeadCirc
        0.0001401935     0.0065890929     1.0000000000     1.0000000000
              Height              BMI BMICatUnder20yrs          BMI_WHO
        0.0056077387     0.0070096733     0.9671947287     0.0112154774
               Pulse         BPSysAve         BPDiaAve           BPSys1
        0.0000000000     0.0000000000     0.0000000000     0.0358895275
              BPDia1           BPSys2           BPDia2           BPSys3
        0.0358895275     0.0208888266     0.0208888266     0.0185055376
              BPDia3     Testosterone       DirectChol          TotChol
        0.0185055376     0.5403056218     0.0508902285     0.0508902285
           UrineVol1       UrineFlow1        UrineVol2       UrineFlow2
        0.0086919950     0.0612645451     0.8429833170     0.8432637039
            Diabetes      DiabetesAge        HealthGen  DaysPhysHlthBad
        0.0002803869     0.9231739801     0.0845366606     0.0849572410
     DaysMentHlthBad   LittleInterest        Depressed     nPregnancies
        0.0849572410     0.1253329595     0.1242114117     0.6676012898
             nBabies       Age1stBaby    SleepHrsNight     SleepTrouble
        0.6921351465     0.7636338147     0.0023832889     0.0000000000
          PhysActive   PhysActiveDays         TVHrsDay       CompHrsDay
        0.0000000000     0.4944623581     0.5049768681     0.5048366746
       TVHrsDayChild  CompHrsDayChild  Alcohol12PlusYr       AlcoholDay
        1.0000000000     1.0000000000     0.1385111454     0.3451563157
         AlcoholYear         SmokeNow         Smoke100        Smoke100n
        0.2191223889     0.5846067573     0.0705173139     0.0705173139
            SmokeAge        Marijuana    AgeFirstMarij     RegularMarij
        0.6014299734     0.3203420721     0.6019907472     0.3203420721
         AgeRegMarij        HardDrugs          SexEver           SexAge
        0.8125613346     0.2072059442     0.2069255573     0.2386092808
     SexNumPartnLife   SexNumPartYear          SameSex      PregnantNow
        0.2123931025     0.3221645871     0.2067853638     0.7755502594
              Gender        BPMissing
        0.0000000000     0.0000000000 

Our columns tend to have very low missing values except for Race3, but
this is such an important covariate that I have to be OK losing half of
the information to get an accurate picture of the underlying structure.

#### First Model

First, I will consider my selected variables of interest to be the full
parameter space, just making sure I dont end up with different sample
sizes when I change models due to missingness:

``` r

dat = dat |> select(SleepTrouble, Age, Gender, BPSysAve, BPDiaAve, Race3, Work, BMI, Diabetes, Smoke100)

dat = na.omit(dat)
nrow(dat)
```

    [1] 3271

Should be more than enough observations for our purposes.

I will start by including these all blindly in the model with no
quadratic terms or interactions and see where it leaves me. Obviously
since we are working with a binary outcome variable, we will be
performing logistic regression and interpreting in terms of odds ratios.

``` r

model1 = glm(SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes + Smoke100 + Age + BPDiaAve + BPSysAve, family="binomial", data=dat)
```

``` r

summary(model1)
```

    Call:
    glm(formula = SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes +
        Smoke100 + Age + BPDiaAve + BPSysAve, family = "binomial",
        data = dat)

    Coefficients:
                    Estimate Std. Error z value Pr(>|z|)
    (Intercept)    -1.831772   0.449894  -4.072 4.67e-05 ***
    Race3Black      0.622336   0.253901   2.451 0.014242 *
    Race3Hispanic   0.201637   0.287266   0.702 0.482731
    Race3Mexican   -0.056308   0.288883  -0.195 0.845459
    Race3White      0.956646   0.225149   4.249 2.15e-05 ***
    Race3Other      0.593597   0.345726   1.717 0.085987 .
    Gendermale     -0.428972   0.085102  -5.041 4.64e-07 ***
    WorkNotWorking -0.049210   0.205981  -0.239 0.811178
    WorkWorking    -0.611810   0.199532  -3.066 0.002168 **
    BMI             0.022951   0.006298   3.644 0.000268 ***
    DiabetesYes     0.453346   0.137623   3.294 0.000987 ***
    Smoke100Yes     0.561259   0.084548   6.638 3.17e-11 ***
    Age             0.007495   0.003039   2.466 0.013646 *
    BPDiaAve        0.008070   0.004180   1.931 0.053542 .
    BPSysAve       -0.009993   0.003171  -3.151 0.001626 **
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 3856.4  on 3270  degrees of freedom
    Residual deviance: 3588.8  on 3256  degrees of freedom
    AIC: 3618.8

    Number of Fisher Scoring iterations: 4

And now lets see if our previously seen age^2 would improve the model at
all:

``` r

model2 = glm(SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes + Smoke100 + Age + I(Age^2) + BPDiaAve + BPSysAve, family="binomial", data=dat)
```

``` r

summary(model2)
```

    Call:
    glm(formula = SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes +
        Smoke100 + Age + I(Age^2) + BPDiaAve + BPSysAve, family = "binomial",
        data = dat)

    Coefficients:
                     Estimate Std. Error z value Pr(>|z|)
    (Intercept)    -3.0325258  0.5570218  -5.444 5.20e-08 ***
    Race3Black      0.6086783  0.2545825   2.391 0.016808 *
    Race3Hispanic   0.2056896  0.2882479   0.714 0.475483
    Race3Mexican   -0.0636355  0.2896180  -0.220 0.826088
    Race3White      0.9658630  0.2257535   4.278 1.88e-05 ***
    Race3Other      0.6129561  0.3459215   1.772 0.076403 .
    Gendermale     -0.4267630  0.0852390  -5.007 5.54e-07 ***
    WorkNotWorking  0.0085874  0.2071875   0.041 0.966939
    WorkWorking    -0.6581386  0.2007248  -3.279 0.001042 **
    BMI             0.0216825  0.0063433   3.418 0.000630 ***
    DiabetesYes     0.4469903  0.1378593   3.242 0.001185 **
    Smoke100Yes     0.5471679  0.0847562   6.456 1.08e-10 ***
    Age             0.0731860  0.0180431   4.056 4.99e-05 ***
    I(Age^2)       -0.0007041  0.0001902  -3.702 0.000214 ***
    BPDiaAve        0.0023539  0.0044479   0.529 0.596661
    BPSysAve       -0.0075513  0.0032287  -2.339 0.019345 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 3856.4  on 3270  degrees of freedom
    Residual deviance: 3574.9  on 3255  degrees of freedom
    AIC: 3606.9

    Number of Fisher Scoring iterations: 4

Our AIC has dropped, meaning that quadratic age is explaining a decent
amount of variance. It also has a highly statistically significant
p-value, which is consistent with it being an improvement over linear
age.

Before I make any conclusions I do want to see if there are any
interactions between Age and blood pressure stats that could be
significant:

``` r

modelSysInteract = glm(SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes + Smoke100 + Age + I(Age^2) + BPDiaAve + Age * BPSysAve + I(Age^2) * BPSysAve, family="binomial", data=dat)

modelDiaInteract = glm(SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes + Smoke100 + Age + I(Age^2) + BPSysAve + Age * BPDiaAve + I(Age^2) * BPDiaAve, family="binomial", data=dat)
```

``` r

summary(modelSysInteract)
```

    Call:
    glm(formula = SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes +
        Smoke100 + Age + I(Age^2) + BPDiaAve + Age * BPSysAve + I(Age^2) *
        BPSysAve, family = "binomial", data = dat)

    Coefficients:
                        Estimate Std. Error z value Pr(>|z|)
    (Intercept)        3.932e+00  3.070e+00   1.281 0.200275
    Race3Black         5.876e-01  2.550e-01   2.304 0.021208 *
    Race3Hispanic      1.876e-01  2.884e-01   0.651 0.515314
    Race3Mexican      -9.147e-02  2.900e-01  -0.315 0.752419
    Race3White         9.508e-01  2.261e-01   4.205 2.61e-05 ***
    Race3Other         6.140e-01  3.474e-01   1.768 0.077129 .
    Gendermale        -4.158e-01  8.669e-02  -4.796 1.62e-06 ***
    WorkNotWorking     3.792e-03  2.077e-01   0.018 0.985432
    WorkWorking       -6.680e-01  2.013e-01  -3.318 0.000906 ***
    BMI                2.211e-02  6.423e-03   3.442 0.000577 ***
    DiabetesYes        4.371e-01  1.384e-01   3.158 0.001590 **
    Smoke100Yes        5.445e-01  8.489e-02   6.414 1.42e-10 ***
    Age               -2.343e-01  1.272e-01  -1.843 0.065360 .
    I(Age^2)           2.395e-03  1.267e-03   1.891 0.058679 .
    BPDiaAve           1.812e-03  4.478e-03   0.405 0.685691
    BPSysAve          -6.628e-02  2.641e-02  -2.509 0.012095 *
    Age:BPSysAve       2.588e-03  1.071e-03   2.415 0.015723 *
    I(Age^2):BPSysAve -2.590e-05  1.051e-05  -2.465 0.013706 *
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 3856.4  on 3270  degrees of freedom
    Residual deviance: 3568.7  on 3253  degrees of freedom
    AIC: 3604.7

    Number of Fisher Scoring iterations: 4

``` r

summary(modelDiaInteract)
```

    Call:
    glm(formula = SleepTrouble ~ Race3 + Gender + Work + BMI + Diabetes +
        Smoke100 + Age + I(Age^2) + BPSysAve + Age * BPDiaAve + I(Age^2) *
        BPDiaAve, family = "binomial", data = dat)

    Coefficients:
                        Estimate Std. Error z value Pr(>|z|)
    (Intercept)       -4.664e-01  2.382e+00  -0.196 0.844790
    Race3Black         5.943e-01  2.548e-01   2.332 0.019693 *
    Race3Hispanic      1.861e-01  2.886e-01   0.645 0.519002
    Race3Mexican      -7.987e-02  2.900e-01  -0.275 0.782954
    Race3White         9.594e-01  2.258e-01   4.249 2.15e-05 ***
    Race3Other         6.004e-01  3.463e-01   1.734 0.082976 .
    Gendermale        -4.223e-01  8.542e-02  -4.944 7.65e-07 ***
    WorkNotWorking     1.741e-03  2.071e-01   0.008 0.993291
    WorkWorking       -6.640e-01  2.006e-01  -3.309 0.000935 ***
    BMI                2.291e-02  6.440e-03   3.558 0.000374 ***
    DiabetesYes        4.447e-01  1.379e-01   3.225 0.001258 **
    Smoke100Yes        5.442e-01  8.485e-02   6.414 1.42e-10 ***
    Age               -2.315e-02  1.026e-01  -0.226 0.821500
    I(Age^2)           1.122e-04  1.042e-03   0.108 0.914225
    BPSysAve          -7.934e-03  3.242e-03  -2.447 0.014393 *
    BPDiaAve          -3.448e-02  3.366e-02  -1.024 0.305698
    Age:BPDiaAve       1.386e-03  1.464e-03   0.947 0.343712
    I(Age^2):BPDiaAve -1.170e-05  1.485e-05  -0.788 0.430833
    ---
    Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

    (Dispersion parameter for binomial family taken to be 1)

        Null deviance: 3856.4  on 3270  degrees of freedom
    Residual deviance: 3573.2  on 3253  degrees of freedom
    AIC: 3609.2

    Number of Fisher Scoring iterations: 4

Clearly the systolic interaction is actually significant both due to the
significant p-values and the overall drop in AIC, so I deem this my best
available model.

### Conclusions

From our logistic regression models I conclude that systolic blood
pressure is a much better predictor of sleep trouble than diastolic
blood pressure, especially when we consider its interaction with age.
Setting effect modification briefly aside, if we adjust for quadratic
age, race, Smoke100 (having smoked 100 cigarettes in one’s life),
Gender, working vs not working, BMI, and Diabetes, we would conclude
that the odds of reporting trouble sleeping for a person aged 16-79 with
a 10-unit increase in BPSysAve are $`e^{10 * -0.0075513} = 0.927`$ times
that of a person with baseline level of BPSysAve. This is hardly what we
would expect, as we associate lower blood pressure (within reason) with
health.

As we found the interaction between quadratic age and BPSysAve
significant, it makes more sense to interpret for different ages:

``` r

ages = seq(25,75,10)
true_coefficients = modelSysInteract$coefficients[16] + ages*modelSysInteract$coefficients[17] + ages^2 * modelSysInteract$coefficients[18]

exp(10*true_coefficients)
```

    [1] 0.8371261 0.9282859 0.9774095 0.9771814 0.9276363 0.8361499

Above are the odds ratios at ages 25, 35, 45, 55, 65, and 75,
respectively for a 10-unit increase in BPSysAve.

Shockingly, we still see that higher blood pressure predicts a lower
likelihood of self-reporting sleep, especially at the extreme ends of
age (25 and 75 here).

#### Limitations

There are obvious limitations to this analysis, the main one being that
this is a self-reported statistic and is thus incredibly unreliable.
Someone who has been struggling mildly with sleep problems all their
life will probably be less likely to report sleep trouble than someone
who usually sleeps fine but has recently been having difficulty.

That said, our analysis can simply be stated as increasing the
likelihood of *reporting* sleep problems, and at least then it is being
presented accurately.

We also did see that women were much more likely to be missing BP
readings and thus be excluded from our model, but given that Gender was
included in the final model this should not play too much effect as I
don’t believe this to be Not At Random missingness.

### Bibliography

Al Haddad, Nadia, Christy Costanian, Victor Zibara, et al. 2023. “The
Association Between Sleep Disturbances and Blood Pressure Variability: A
Review of the Literature.” *Journal of Clinical Sleep Medicine : JCSM :
Official Publication of the American Academy of Sleep Medicine* 19 (8):
1533–44. <https://doi.org/10.5664/jcsm.10566>.

Hou, Xinran, Jiajia Hu, E. Wang, et al. 2023. “Self-Reported Sleep
Disturbance Is an Independent Predictor of All-Cause Mortality and
Respiratory Disease Mortality in US Adults: A Population-Based
Prospective Cohort Study.” *International Journal of Public Health*
(Switzerland) 68: 1605538. <https://doi.org/10.3389/ijph.2023.1605538>.
