# Boston Airbnb Pricing Analysis

What should a new two-bedroom Back Bay rental charge per night? This project uses multiple regression in R to answer that for HarborStay Boston Rentals, a fictional property-management company.

**Recommendation: launch at \$365 per night.** The model estimates \$367, with a 95% prediction interval of \$266 to \$468.

[Read the full report (PDF)](report/boston_airbnb_pricing_report.pdf) · [View the R analysis](analysis/airbnb_pricing_analysis.md)

## Key findings

The final model explains about 78% of the variation in nightly price across 650 listings. Holding the other variables in the model constant:

| Feature | Associated price difference |
|---|---|
| Downtown vs. Allston | +\$83 |
| Entire home vs. private room | +\$68 |
| Back Bay vs. Allston | +\$63 |
| Each additional bathroom | +\$24 |
| Each additional guest | +\$22 |
| Each additional bedroom | +\$18 |
| Superhost | +\$11 |
| Instant booking | +\$10 |

Review score, number of reviews, availability and number of beds added little once the other variables were included.

![Nightly price by guest capacity](images/price_by_guest_capacity.png)

![Nightly price by neighborhood](images/price_by_neighborhood.png)

## Why \$365

- It is close to the model estimate of \$367.
- It is above the \$339 median of the 11 Back Bay entire homes that host four guests, but within their middle 50% (\$297 to \$371).
- Only three of those homes have two bedrooms, and all are priced lower (\$258 to \$339), so early bookings should be watched closely.

## Method

1. Checked the data for missing values, duplicates and outliers. Nine high-priced listings were kept because they were plausible for larger homes.
2. Explored price by size, room type and neighborhood.
3. Fit a full regression with 12 predictors, then used backward AIC selection to reduce it to 8.
4. Checked residuals, multicollinearity (VIF) and influential listings (Cook's distance).
5. Predicted the target listing's price and compared it with similar Back Bay homes.

## Limitations

- The dataset is synthetic, so the results are not a guide to real Boston prices.
- The results show associations, not cause and effect.
- Predictions are less precise for expensive listings.
- The data has no dates, bookings or occupancy, so it cannot capture seasonality or show which price earns the most revenue.

## Run it yourself

The data is not included; see [data/README.md](data/README.md). With the file in `data/`, run this in R from the repository's main folder:

```r
install.packages(c("readxl", "corrplot", "car", "rmarkdown"))
rmarkdown::render("analysis/airbnb_pricing_analysis.Rmd")
```

The R analysis and the report use the same model and reach the same estimate and recommendation. Their room-type coefficients look different because the R analysis compares against entire homes and the report compares against private rooms. This does not change the predictions.

## My role

I (Igor Lopes) worked on the R code and the data checks, including checking the dataset for missing values, duplicates and outliers.

## Team

Clifford Weed, Igor Lopes, Lyse-Myrtha Marcelus and Yadiris Vega

Group project for OPIM 5603, Statistics in Business Analytics, University of Connecticut, November 2026.
