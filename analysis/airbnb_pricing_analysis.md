Boston Airbnb Listing Price Analysis
================
Clifford Weed, Igor Lopes, Lyse-Myrtha Marcelus, Yadiris Vega
November 11, 2026

- [Data preparation](#data-preparation)
- [Descriptive statistics](#descriptive-statistics)
- [Visual analysis](#visual-analysis)
- [Full regression model](#full-regression-model)
- [Reduced model](#reduced-model)
- [Diagnostics](#diagnostics)
- [Categorical variables](#categorical-variables)
- [Pricing recommendation](#pricing-recommendation)

## Data preparation

``` r
library(readxl)
airbnb <- read_excel("../data/Case2_Airbnb_Boston_Data.xlsx", sheet = "Student_Data")
```

``` r
dim(airbnb)
```

    ## [1] 650  14

``` r
str(airbnb)
```

    ## tibble [650 x 14] (S3: tbl_df/tbl/data.frame)
    ##  $ Listing_ID       : chr [1:650] "BOS0001" "BOS0002" "BOS0003" "BOS0004" ...
    ##  $ Nightly_Price_USD: num [1:650] 121 493 112 325 243 166 306 314 358 179 ...
    ##  $ Room_Type        : chr [1:650] "Private room" "Entire home/apt" "Private room" "Entire home/apt" ...
    ##  $ Neighborhood     : chr [1:650] "Roxbury" "Back Bay" "Beacon Hill" "Jamaica Plain" ...
    ##  $ Accommodates     : num [1:650] 2 7 2 4 1 1 2 4 7 2 ...
    ##  $ Bedrooms         : num [1:650] 1 3 1 1 1 0 1 2 3 1 ...
    ##  $ Bathrooms        : num [1:650] 1 1.5 0.5 0.5 1 1 1.5 1 1 1 ...
    ##  $ Beds             : num [1:650] 1 4 1 2 1 1 1 2 4 1 ...
    ##  $ Minimum_Nights   : num [1:650] 1 14 2 1 1 1 3 2 7 1 ...
    ##  $ Review_Score     : num [1:650] 4.67 4.8 4.38 4.48 4.69 4.67 4.41 4.58 5 4.56 ...
    ##  $ Number_of_Reviews: num [1:650] 63 43 38 228 5 26 46 4 40 13 ...
    ##  $ Availability_365 : num [1:650] 263 0 185 203 282 169 202 116 315 279 ...
    ##  $ Superhost        : chr [1:650] "Yes" "No" "No" "No" ...
    ##  $ Instant_Bookable : chr [1:650] "No" "Yes" "Yes" "No" ...

``` r
sum(duplicated(airbnb))
```

    ## [1] 0

``` r
colSums(is.na(airbnb))
```

    ##        Listing_ID Nightly_Price_USD         Room_Type      Neighborhood 
    ##                 0                 0                 0                 0 
    ##      Accommodates          Bedrooms         Bathrooms              Beds 
    ##                 0                 0                 0                 0 
    ##    Minimum_Nights      Review_Score Number_of_Reviews  Availability_365 
    ##                 0                 0                 0                 0 
    ##         Superhost  Instant_Bookable 
    ##                 0                 0

The dataset was imported from the **Student_Data** sheet and contains
650 listings and 14 variables. The checks found 0 duplicate rows and 0
missing values, so no observations needed to be removed or corrected.
Nightly_Price_USD is the response variable, and the other variables are
possible predictors.

``` r
airbnb$Room_Type <- factor(airbnb$Room_Type)
airbnb$Neighborhood <- factor(airbnb$Neighborhood)
airbnb$Superhost <- factor(airbnb$Superhost)
airbnb$Instant_Bookable <- factor(airbnb$Instant_Bookable)

levels(airbnb$Room_Type)
```

    ## [1] "Entire home/apt" "Private room"    "Shared room"

``` r
levels(airbnb$Neighborhood)
```

    ##  [1] "Allston"       "Back Bay"      "Beacon Hill"   "Charlestown"  
    ##  [5] "Dorchester"    "Downtown"      "East Boston"   "Fenway"       
    ##  [9] "Jamaica Plain" "Roxbury"       "South End"

Room_Type, Neighborhood, Superhost and Instant_Bookable were converted
to factors. R uses the first level of each factor as the reference
category: Entire home/apt room_type and Allston for Neighborhood, and
“No” for Superhost and Instant_Bookable. In the regression, each
category’s coefficient is read as the difference compared with a similar
listing in the reference category.

## Descriptive statistics

``` r
summary(airbnb$Nightly_Price_USD)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##    57.0   196.0   263.0   272.0   336.8   636.0

``` r
sd(airbnb$Nightly_Price_USD)
```

    ## [1] 106.3994

``` r
table(airbnb$Room_Type)
```

    ## 
    ## Entire home/apt    Private room     Shared room 
    ##             460             157              33

``` r
table(airbnb$Neighborhood)
```

    ## 
    ##       Allston      Back Bay   Beacon Hill   Charlestown    Dorchester 
    ##            88            58            42            42            63 
    ##      Downtown   East Boston        Fenway Jamaica Plain       Roxbury 
    ##            55            65            73            68            36 
    ##     South End 
    ##            60

``` r
round(prop.table(table(airbnb$Room_Type)) * 100, 1)
```

    ## 
    ## Entire home/apt    Private room     Shared room 
    ##            70.8            24.2             5.1

The sample is mostly entire homes/apartments (70.8%), followed by
private rooms (24.2%) and shared rooms (5.1%). Because there are only 33
shared rooms, results for that category are less precise. All 11
neighborhoods are represented, ranging from 36 listings (Roxbury) to 88
(Allston). Back Bay, the target neighborhood, has 58 listings. About
33.4% of hosts are Superhosts and 59.1% of listings allow instant
booking.

``` r
num_vars <- c("Nightly_Price_USD","Accommodates","Bedrooms","Bathrooms","Beds","Minimum_Nights","Review_Score","Number_of_Reviews","Availability_365")

desc <- sapply(airbnb[num_vars], function(x) c(
  n = length(x), Mean = mean(x), Median = median(x), SD = sd(x), Min = min(x), Q1 = quantile(x, 0.25), Q3 = quantile(x, 0.75), Max = max(x)))

round(t(desc), 2)
```

    ##                     n   Mean Median     SD   Min Q1.25% Q3.75% Max
    ## Nightly_Price_USD 650 272.01 263.00 106.40 57.00 196.00 336.75 636
    ## Accommodates      650   3.83   3.00   2.17  1.00   2.00   5.00  10
    ## Bedrooms          650   1.47   1.00   0.94  0.00   1.00   2.00   4
    ## Bathrooms         650   1.12   1.00   0.37  0.50   1.00   1.50   2
    ## Beds              650   2.03   2.00   1.09  1.00   1.00   3.00   6
    ## Minimum_Nights    650   5.18   2.00   7.69  1.00   1.00   4.00  30
    ## Review_Score      650   4.71   4.73   0.21  4.13   4.57   4.88   5
    ## Number_of_Reviews 650  50.75  39.00  39.08  2.00  23.00  69.00 228
    ## Availability_365  650 189.48 194.50  98.48  0.00 124.25 263.00 365

The median nightly price is \$263 and the mean is \$272.01. Because the
mean is higher than the median, prices are slightly right-skewed: a few
expensive listings pull the average up. The middle half of listings
charge between \$196 (Q1) and \$336.75 (Q3). The typical listing hosts
about 3 guests with 1 bedroom and 1 bathroom (medians). Bedrooms has a
minimum of 0, which represents studios rather than errors. Review scores
vary very little (from 4.13 to 5.00, SD = 0.21), which suggests they may
not explain much of the price differences. Minimum nights is highly
skewed: the median is 2 nights, but some listings require up to 30.

``` r
boxplot(airbnb$Nightly_Price_USD, horizontal = TRUE,
        main = "Nightly price", xlab = "USD")
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

``` r
Q1 <- quantile(airbnb$Nightly_Price_USD, 0.25)
Q3 <- quantile(airbnb$Nightly_Price_USD, 0.75)
upper <- Q3 + 1.5 * (Q3 -Q1)
upper
```

    ##     75% 
    ## 547.875

``` r
sum(airbnb$Nightly_Price_USD > upper)
```

    ## [1] 9

``` r
airbnb[airbnb$Nightly_Price_USD > upper,
       c("Nightly_Price_USD", "Room_Type", "Neighborhood","Accommodates","Bedrooms")]
```

    ## # A tibble: 9 x 5
    ##   Nightly_Price_USD Room_Type       Neighborhood  Accommodates Bedrooms
    ##               <dbl> <fct>           <fct>                <dbl>    <dbl>
    ## 1               636 Entire home/apt Roxbury                  8        3
    ## 2               626 Entire home/apt Dorchester              10        4
    ## 3               564 Entire home/apt Beacon Hill             10        4
    ## 4               553 Entire home/apt Allston                  6        2
    ## 5               558 Entire home/apt Downtown                 7        3
    ## 6               572 Entire home/apt Dorchester              10        4
    ## 7               615 Entire home/apt Downtown                 7        3
    ## 8               576 Entire home/apt Jamaica Plain            5        2
    ## 9               601 Entire home/apt Downtown                 8        2

Using the 1.5×IQR rule, prices above \$547.88 are flagged as unusual,
and 9 listings exceed this cutoff. All of them are entire
homes/apartments that host 5 to 10 guests, located in a mix of
neighborhoods, from premium areas such as Downtown and Beacon Hill to
lower-priced areas such as Roxbury and Dorchester. Their high prices
reflect large listings rather than data errors, so no observations were
deleted.

## Visual analysis

``` r
hist(airbnb$Nightly_Price_USD, breaks = 25, main = "Distribution of nightly prices", xlab = "Nightly price (USD)", ylab = "Number of listings", col = "lightblue")

abline(v = median(airbnb$Nightly_Price_USD),lty=2,lwd=2)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-9-1.png)<!-- -->

Most listings are priced between \$150 and \$400 per night, with the
most common range around \$250-\$300. The distribution has a longer tail
to the right, confirming that prices are slightly right-skewed.

``` r
plot(airbnb$Accommodates, airbnb$Nightly_Price_USD, main = "Nightly price vs. guest capacity", xlab = "Maximum number of guests", ylab = "Nightly price (USD)", pch = 19, col = rgb(0, 0.4, 0.5, 0.3))

abline(lm(Nightly_Price_USD ~ Accommodates, data = airbnb), lwd = 2)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-10-1.png)<!-- -->

``` r
cor(airbnb$Accommodates, airbnb$Nightly_Price_USD)
```

    ## [1] 0.7975469

Interpretation: Nightly price rises steadily with guest capacity, and
the relationship is strong and positive (r = 0.80). The fitted line
suggests each additional guest is associated with roughly \$39 more per
night when no other factors are considered. Prices also vary more for
larger listings: small listings cluster tightly, while listings for 7-10
guests range from about \$300 to over \$600.

``` r
boxplot(Nightly_Price_USD ~ Bedrooms, data = airbnb,
        main = "Nightly Price by number of bedrooms",
        xlab = "Bedrooms (0 = studio)", ylab = "Nightly price (USD)",
        col = "lightblue", las = 1)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
cor(airbnb$Bedrooms, airbnb$Nightly_Price_USD)
```

    ## [1] 0.7038193

``` r
cor(airbnb$Bedrooms, airbnb$Accommodates)
```

    ## [1] 0.8487855

The median nightly price rises with each additional bedroom, from
studios (0 bedrooms) to 4-bedroom listings, showing a strong positive
relationship (r = 0.70). However, bedrooms are also highly correlated
with guest capacity (r = 0.85): listings with more bedrooms usually host
more guests. Because the two variables carry much of the same
information, it may be hard for the regression to separate their
individual effects. This is a sign of possible multicollinearity.

``` r
boxplot(Nightly_Price_USD ~ Room_Type, data = airbnb,
        cex.axis = 0.8,
        main = "Nightly price by room type",
        xlab = "Room type", ylab = "Nightly price (USD)",
        col = c("lightblue", "orange", "plum"), las = 1)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-12-1.png)<!-- -->

``` r
tapply(airbnb$Nightly_Price_USD, airbnb$Room_Type, median)
```

    ## Entire home/apt    Private room     Shared room 
    ##             303             178             139

Room type is clearly related to price. Entire homes/apartments have the
highest median price (\$303), followed by private rooms (\$178) and
shared rooms (\$139). However, entire homes also tend to be larger, so
part of this gap may reflect size rather than room type itself. The
regression will separate these effects.

``` r
nb_order <- reorder(airbnb$Neighborhood, airbnb$Nightly_Price_USD, median)
par(mar = c(5, 9, 4, 2))
boxplot(airbnb$Nightly_Price_USD ~ nb_order, horizontal = TRUE, las = 1,
        main = "Nightly price by neighborhood",
        xlab = "Nightly price (USD)", ylab = "", col = "lightblue",
        cex.axis = 0.7)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

``` r
par(mar = c(5, 4, 4, 2))
```

Median prices differ noticeably across neighborhoods, from about \$206
in Dorchester to about \$315 in Downtown. Back Bay, the target
neighborhood, has the second-highest median (about \$309), which
supports pricing the new listing above the citywide median of \$263.
However, the boxes overlap considerably, so neighborhood alone does not
determine price; size and room type also matter.

``` r
library(corrplot)
```

    ## corrplot 0.92 loaded

``` r
cm <- cor(airbnb[num_vars])
corrplot(cm, method = "color", type = "upper",
         addCoef.col = "black", number.cex = 0.7,
         tl.col = "black", tl.cex = 0.8)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

## Full regression model

``` r
full <- lm(Nightly_Price_USD ~ Accommodates + Bedrooms + Bathrooms + Beds +
             Minimum_Nights + Review_Score + Number_of_Reviews + Availability_365 +
             Room_Type + Neighborhood + Superhost + Instant_Bookable,
           data = airbnb)
summary(full)
```

    ## 
    ## Call:
    ## lm(formula = Nightly_Price_USD ~ Accommodates + Bedrooms + Bathrooms + 
    ##     Beds + Minimum_Nights + Review_Score + Number_of_Reviews + 
    ##     Availability_365 + Room_Type + Neighborhood + Superhost + 
    ##     Instant_Bookable, data = airbnb)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -140.705  -31.310   -1.609   23.705  264.976 
    ## 
    ## Coefficients:
    ##                            Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)                87.58226   48.16645   1.818 0.069491 .  
    ## Accommodates               22.73286    2.29994   9.884  < 2e-16 ***
    ## Bedrooms                   17.86287    4.54860   3.927 9.55e-05 ***
    ## Bathrooms                  23.32726    6.52074   3.577 0.000374 ***
    ## Beds                       -1.77136    3.15764  -0.561 0.575016    
    ## Minimum_Nights             -0.72251    0.26205  -2.757 0.006002 ** 
    ## Review_Score                9.57442    9.88838   0.968 0.333293    
    ## Number_of_Reviews          -0.02937    0.05230  -0.562 0.574633    
    ## Availability_365           -0.02204    0.02046  -1.077 0.281788    
    ## Room_TypePrivate room     -67.55094    5.74707 -11.754  < 2e-16 ***
    ## Room_TypeShared room      -86.00043    9.96010  -8.634  < 2e-16 ***
    ## NeighborhoodBack Bay       62.96437    8.61365   7.310 8.18e-13 ***
    ## NeighborhoodBeacon Hill    44.83890    9.57584   4.683 3.48e-06 ***
    ## NeighborhoodCharlestown    19.52915    9.57953   2.039 0.041906 *  
    ## NeighborhoodDorchester      2.09044    8.42010   0.248 0.804008    
    ## NeighborhoodDowntown       83.66574    8.75529   9.556  < 2e-16 ***
    ## NeighborhoodEast Boston     1.61691    8.32387   0.194 0.846043    
    ## NeighborhoodFenway         27.29586    8.07615   3.380 0.000770 ***
    ## NeighborhoodJamaica Plain  10.98928    8.21309   1.338 0.181375    
    ## NeighborhoodRoxbury       -17.87689   10.10984  -1.768 0.077503 .  
    ## NeighborhoodSouth End      45.88999    8.51832   5.387 1.01e-07 ***
    ## SuperhostYes               10.40055    4.33212   2.401 0.016650 *  
    ## Instant_BookableYes         9.46309    4.07306   2.323 0.020480 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 50.72 on 627 degrees of freedom
    ## Multiple R-squared:  0.7805, Adjusted R-squared:  0.7728 
    ## F-statistic: 101.3 on 22 and 627 DF,  p-value: < 2.2e-16

The full model explains about 78% of the differences in nightly price
(R² = 0.78, adjusted R² = 0.77), and its typical prediction error is
about \$51. Overall, the model is clearly significant (p \< 0.001).

Holding everything else the same:

- Each extra guest adds about \$23 per night, each bedroom about \$18,
  and each bathroom about \$23.
- A private room costs about \$68 less, and a shared room about \$86
  less, than a similar entire home.
- Compared with a similar listing in Allston, Downtown costs about \$84
  more and Back Bay about \$63 more.
- Superhost and instant-bookable listings cost about \$10 more each.

Four variables are not significant (p \> 0.05): Beds, Review_Score,
Number_of_Reviews and Availability_365. Beds repeats the information
already in guests and bedrooms, and the other three are barely related
to price. These results show associations, not cause and effect.

## Reduced model

``` r
reduced <- step(full, direction = "backward", trace = 0)
summary(reduced)
```

    ## 
    ## Call:
    ## lm(formula = Nightly_Price_USD ~ Accommodates + Bedrooms + Bathrooms + 
    ##     Minimum_Nights + Room_Type + Neighborhood + Superhost + Instant_Bookable, 
    ##     data = airbnb)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -142.391  -32.543   -1.993   24.818  261.119 
    ## 
    ## Coefficients:
    ##                           Estimate Std. Error t value Pr(>|t|)    
    ## (Intercept)               125.2605     9.7186  12.889  < 2e-16 ***
    ## Accommodates               22.0799     2.0065  11.004  < 2e-16 ***
    ## Bedrooms                   17.6252     4.5138   3.905 0.000104 ***
    ## Bathrooms                  24.1646     6.4859   3.726 0.000212 ***
    ## Minimum_Nights             -0.7021     0.2612  -2.688 0.007378 ** 
    ## Room_TypePrivate room     -67.8061     5.7117 -11.871  < 2e-16 ***
    ## Room_TypeShared room      -85.4879     9.9155  -8.622  < 2e-16 ***
    ## NeighborhoodBack Bay       63.0712     8.6020   7.332 6.97e-13 ***
    ## NeighborhoodBeacon Hill    44.3581     9.5207   4.659 3.88e-06 ***
    ## NeighborhoodCharlestown    19.8095     9.5568   2.073 0.038594 *  
    ## NeighborhoodDorchester      1.2087     8.3833   0.144 0.885409    
    ## NeighborhoodDowntown       83.2285     8.7400   9.523  < 2e-16 ***
    ## NeighborhoodEast Boston     1.7696     8.3073   0.213 0.831377    
    ## NeighborhoodFenway         27.2645     8.0611   3.382 0.000763 ***
    ## NeighborhoodJamaica Plain  11.0057     8.1987   1.342 0.179961    
    ## NeighborhoodRoxbury       -18.6640    10.0790  -1.852 0.064526 .  
    ## NeighborhoodSouth End      46.2110     8.4965   5.439 7.68e-08 ***
    ## SuperhostYes               10.7683     4.2621   2.527 0.011762 *  
    ## Instant_BookableYes         9.5023     4.0639   2.338 0.019688 *  
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 50.67 on 631 degrees of freedom
    ## Multiple R-squared:  0.7795, Adjusted R-squared:  0.7732 
    ## F-statistic: 123.9 on 18 and 631 DF,  p-value: < 2.2e-16

``` r
summary(full)$adj.r.squared
```

    ## [1] 0.7728042

``` r
summary(reduced)$adj.r.squared
```

    ## [1] 0.7732063

``` r
AIC(full)
```

    ## [1] 6973.3

``` r
AIC(reduced)
```

    ## [1] 6968.283

Backward elimination (step) removed four variables: Beds, Review_Score,
Number_of_Reviews and Availability_365. The reduced model is slightly
better on every measure: adjusted R² rose from 0.7728 to 0.7732, AIC
fell from 6973.3 to 6968.3, and the typical error fell from \$50.72 to
\$50.67. Removing these variables costs no explanatory power and makes
the model simpler and easier to explain, so the reduced model is used as
the final pricing model. All remaining variables except a few
neighborhood categories are statistically significant.

## Diagnostics

``` r
plot(reduced, which = 1)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

``` r
plot(reduced, which = 2)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-18-2.png)<!-- -->

The residuals-vs-fitted plot shows no curved pattern (the red line stays
near zero), so a linear model is reasonable. However, the spread of
residuals widens for higher predicted prices (a funnel shape), meaning
the model is less precise for expensive listings. The Q-Q plot follows
the line in the middle but bends upward on the right, showing a few
listings (such as 16, 246 and 501) priced much higher than predicted.
With 650 listings, the estimates remain reliable, but predictions for
high-priced listings, like the Back Bay target, should be treated with
some caution.

``` r
library(car)
```

    ## Loading required package: carData

``` r
vif(reduced)
```

    ##                      GVIF Df GVIF^(1/(2*Df))
    ## Accommodates     4.798246  1        2.190490
    ## Bedrooms         4.521231  1        2.126319
    ## Bathrooms        1.439323  1        1.199718
    ## Minimum_Nights   1.020402  1        1.010149
    ## Room_Type        1.689248  2        1.140049
    ## Neighborhood     1.097664 10        1.004670
    ## Superhost        1.022737  1        1.011304
    ## Instant_Bookable 1.010845  1        1.005408

``` r
vif(full)
```

    ##                       GVIF Df GVIF^(1/(2*Df))
    ## Accommodates      6.293330  1        2.508651
    ## Bedrooms          4.583161  1        2.140832
    ## Bathrooms         1.452237  1        1.205088
    ## Beds              2.997578  1        1.731352
    ## Minimum_Nights    1.025270  1        1.012556
    ## Review_Score      1.064535  1        1.031763
    ## Number_of_Reviews 1.054237  1        1.026760
    ## Availability_365  1.024720  1        1.012284
    ## Room_Type         1.726111  2        1.146218
    ## Neighborhood      1.145284 10        1.006806
    ## Superhost         1.054769  1        1.027019
    ## Instant_Bookable  1.013590  1        1.006772

VIF was used to check for multicollinearity. In the full model,
Accommodates had a VIF of 6.29, above the common warning level of 5,
because it overlaps with Bedrooms and Beds (all measure listing size).
After Beds was removed in the reduced model, Accommodates dropped to
4.80 and all VIFs are below 5. Accommodates and Bedrooms still share
some information, but both remain significant and are kept.

``` r
cd <- cooks.distance(reduced)
plot(reduced, which = 4)
```

![](airbnb_pricing_analysis_files/figure-gfm/unnamed-chunk-21-1.png)<!-- -->

``` r
max(cd)
```

    ## [1] 0.0548174

``` r
sum(cd > 4 / nrow(airbnb))
```

    ## [1] 35

Cook’s distance was used to check for influential listings. The largest
value is 0.055 (listing 16), far below the common concern level of
0.5-1, so no single listing has an outsized effect on the model.
Thirty-five listings exceed the 4/n rule of thumb, which is expected
with 650 observations. The most influential listings (16, 152 and 501)
are large, high-priced homes already identified as outliers in the
outlier check above. Since none materially changes the model, all
observations are kept and the conclusions are robust.

## Categorical variables

``` r
no_neigh <- update(reduced, . ~ . - Neighborhood)
summary(no_neigh)$r.squared
```

    ## [1] 0.709088

``` r
summary(reduced)$r.squared
```

    ## [1] 0.7794964

``` r
anova(no_neigh, reduced)
```

    ## Analysis of Variance Table
    ## 
    ## Model 1: Nightly_Price_USD ~ Accommodates + Bedrooms + Bathrooms + Minimum_Nights + 
    ##     Room_Type + Superhost + Instant_Bookable
    ## Model 2: Nightly_Price_USD ~ Accommodates + Bedrooms + Bathrooms + Minimum_Nights + 
    ##     Room_Type + Neighborhood + Superhost + Instant_Bookable
    ##   Res.Df     RSS Df Sum of Sq      F    Pr(>F)    
    ## 1    641 2137395                                  
    ## 2    631 1620089 10    517306 20.148 < 2.2e-16 ***
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1

**Room type.** After controlling for size, location and host features, a
private room is associated with about \$68 less per night, and a shared
room about \$85 less, than a comparable entire home/apartment. This is
smaller than the raw gap seen in the boxplot (about \$125), because
entire homes are also larger; the regression separates the size effect
from the room-type effect.

**Neighborhood.** Neighborhood adds meaningful explanatory power.
Removing it lowers R² from 0.779 to 0.709, and the F-test confirms it
significantly improves the model (F = 20.1, p \< 0.001). Compared with a
similar listing in Allston, Downtown (+\$83) and Back Bay (+\$63) carry
the largest premiums.

**Superhost and Instant Bookable.** Superhost listings are associated
with about \$11 more per night, and instant-bookable listings about \$10
more, than similar listings without these features. Both are
statistically significant (p \< 0.05).

**Statistical vs. economic significance.** Statistically significant
means an effect is unlikely to be zero; economically significant means
it is large enough to matter for pricing. Room type and neighborhood are
both: they shift price by roughly 20–30% of a typical listing. Superhost
and Instant Book are statistically significant but economically small
(about 3–4% of the typical price, and well within the model’s typical
error of about \$51), so they justify only a small price adjustment.

## Pricing recommendation

``` r
target <- data.frame(
  Room_Type = "Entire home/apt",
  Neighborhood = "Back Bay",
  Accommodates = 4,
  Bedrooms = 2,
  Bathrooms = 1.5,
  Beds = 2,
  Minimum_Nights = 2,
  Review_Score = 4.85,
  Number_of_Reviews = 45,
  Availability_365 = 180,
  Superhost = "Yes",
  Instant_Bookable = "Yes")
target
```

    ##         Room_Type Neighborhood Accommodates Bedrooms Bathrooms Beds
    ## 1 Entire home/apt     Back Bay            4        2       1.5    2
    ##   Minimum_Nights Review_Score Number_of_Reviews Availability_365 Superhost
    ## 1              2         4.85                45              180       Yes
    ##   Instant_Bookable
    ## 1              Yes

``` r
predict(reduced, newdata = target, interval = "prediction", level = 0.95)
```

    ##       fit      lwr      upr
    ## 1 367.015 266.1808 467.8491

``` r
comps <- subset(airbnb, Neighborhood == "Back Bay" & Room_Type == "Entire home/apt")
summary(comps$Nightly_Price_USD)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   214.0   288.0   330.0   340.9   397.0   493.0

``` r
comps4 <- subset(comps, Accommodates == 4)
nrow(comps4)
```

    ## [1] 11

``` r
summary(comps4$Nightly_Price_USD)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##   258.0   297.0   339.0   330.4   371.0   377.0

``` r
sort(comps4$Nightly_Price_USD[comps4$Bedrooms == 2])
```

    ## [1] 258 288 339

**Prediction.** Using the reduced model, the predicted nightly price for
the Back Bay listing is \$367, with a 95% prediction interval of \$266
to \$468. The interval is wide because individual listings vary
considerably (typical error about \$51).

**Recommendation: \$365 per night.** This is very close to the model’s
estimate and well within the prediction interval. It is above the median
for comparable Back Bay entire homes (\$330) and for the 11 that also
host four guests (\$339), reflecting the listing’s Superhost status,
instant booking and 1.5 bathrooms. It is still within the middle half of
those four-guest homes (\$297 to \$371). However, only three of them
have two bedrooms, and all are priced lower (\$258 to \$339), so guest
demand should be watched closely after launch.

**What to monitor after launch:**

- **Occupancy and booking speed:** if the calendar fills quickly, raise
  the price gradually; if bookings are slow after 2–3 weeks, consider
  lowering it.
- **Seasonality and events:** the model has no information about dates,
  so prices should be adjusted for busy periods such as graduations,
  conferences and the Boston Marathon.
- **Reviews and Superhost status:** if early reviews are weaker or the
  host loses Superhost status, part of the price premium is no longer
  supported.
