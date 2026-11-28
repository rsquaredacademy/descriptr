
<!-- README.md is generated from README.Rmd. Please edit that file -->

# descriptr

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/descriptr)](https://CRAN.R-project.org/package=descriptr)
[![R-CMD-check](https://github.com/rsquaredacademy/descriptr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/rsquaredacademy/descriptr/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/rsquaredacademy/descriptr/branch/develop/graph/badge.svg)](https://app.codecov.io/gh/rsquaredacademy/descriptr?branch=develop)
<!-- badges: end -->

descriptr helps analysts summarise a dataset before modelling, with
tools for centre, spread, frequency tables and group comparisons.

## Installation

``` r
# Release version from CRAN
install.packages("descriptr")

# Development version from GitHub
# install.packages("pak")
pak::pak("rsquaredacademy/descriptr")
```

## Quick example

`wholesale_customers` records annual spending by 440 wholesale customers
on six product categories. It includes each customer’s sales channel and
region (UCI, CC BY 4.0; see `?wholesale_customers`).

### Profile a spending column

How much does a typical customer spend on fresh products, and how far do
customers vary?

``` r
ds_summary_stats(wholesale_customers, fresh)
#> ------------------------------- Variable: fresh -------------------------------
#> 
#>                                Univariate Analysis                                 
#> 
#>  N                             440.00      Variance                159954927.42 
#>  Missing                         0.00      Std Deviation               12647.33 
#>  Mean                        12000.30      Range                      112148.00 
#>  Median                       8504.00      Interquartile Range         13806.00 
#>  Mode                            3.00      Uncorrected SS       133583357177.00 
#>  Trimmed Mean                10522.73      Corrected SS          70220213138.00 
#>  Skewness                        2.56      Coeff Variation               105.39 
#>  Kurtosis                       11.54      Std Error Mean                602.94 
#> 
#>                                      Quantiles                                      
#> 
#>                  Quantile                                    Value                   
#> 
#>                 Max                                        112151.00                 
#>                 99%                                        56082.61                  
#>                 95%                                        36818.50                  
#>                 90%                                        27090.50                  
#>                 Q3                                         16933.75                  
#>                 Median                                      8504.00                  
#>                 Q1                                          3127.75                  
#>                 10%                                         915.60                   
#>                 5%                                          401.90                   
#>                 1%                                           28.46                   
#>                 Min                                          3.00                    
#> 
#>                                    Extreme Values                                   
#> 
#>                     Low                                      High                    
#> 
#>   Obs                              Value        Obs                              Value  
#>    96                                3          182                              112151 
#>   339                                3          126                              76237  
#>    67                                9          285                              68951  
#>   219                                18          40                              56159  
#>    97                                23         259                              56083
```

- The mean (average) is 12000.30, above the median (middle customer) of
  8504.00, so large buyers lift the average.
- The standard deviation, the typical distance from the mean, is
  12647.33, so spending varies widely.
- Skewness of 2.56 marks a long tail of high spenders.

### Count customers in spending bands

How many customers fall in each fresh-spending band?

``` r
ds_freq_table(wholesale_customers, fresh, 5)
#>                                 Variable: fresh                                 
#> |-----------------------------------------------------------------------------|
#> |       Bins        | Frequency | Cum Frequency |   Percent    | Cum Percent  |
#> |-----------------------------------------------------------------------------|
#> |    3    - 22432.6 |    376    |      376      |    85.45     |    85.45     |
#> |-----------------------------------------------------------------------------|
#> | 22432.6 - 44862.2 |    54     |      430      |    12.27     |    97.73     |
#> |-----------------------------------------------------------------------------|
#> | 44862.2 - 67291.8 |     7     |      437      |     1.59     |    99.32     |
#> |-----------------------------------------------------------------------------|
#> | 67291.8 - 89721.4 |     2     |      439      |     0.45     |    99.77     |
#> |-----------------------------------------------------------------------------|
#> | 89721.4 - 112151  |     1     |      440      |     0.23     |     100      |
#> |-----------------------------------------------------------------------------|
#> |       Total       |    440    |       -       |    100.00    |      -       |
#> |-----------------------------------------------------------------------------|
```

Most customers (376 of 440, 85.45%) spend less than 22432.6, and only
one spends 89721.4 or more.

### Compare channels

Do hotel, restaurant and cafe customers spend more on fresh products
than retail customers?

``` r
by_channel <- ds_group_summary(wholesale_customers, channel, fresh)
by_channel
#>                          fresh by channel                           
#> -------------------------------------------------------------------
#> |     Statistic/Levels|hotel_restaurant_cafe|               retail|
#> -------------------------------------------------------------------
#> |                  Obs|                  298|                  142|
#> |              Missing|                    0|                    0|
#> |              Minimum|                    3|                   18|
#> |              Maximum|               112151|                44466|
#> |                 Mean|             13475.56|              8904.32|
#> |               Median|               9581.5|               5993.5|
#> |                 Mode|                    3|                   18|
#> |       Std. Deviation|             13831.69|              8987.71|
#> |             Variance|            191315579|             80779016|
#> |             Skewness|                 2.51|                 1.59|
#> |             Kurtosis|                10.59|                 2.81|
#> |       Uncorrected SS|         110934764005|          22648593172|
#> |         Corrected SS|          56820727011|          11389841317|
#> |      Coeff Variation|               102.64|               100.94|
#> |      Std. Error Mean|               801.25|               754.23|
#> |                Range|               112148|                44448|
#> |  Interquartile Range|              14204.5|                 9882|
#> -------------------------------------------------------------------
```

Annual fresh spending is 13475.56 on average for hotel, restaurant and
cafe customers, against 8904.32 for retail. The standard deviations,
13831.69 and 8987.71, exceed the gap between the means.

``` r
plot(by_channel)
```

<img src="README-groupPlot-1.png" alt="Box plot of annual fresh spending by channel. Both boxes overlap, and each has a long upper tail of high spenders."  />

The boxes overlap, so channel alone does not separate customers, and
both channels have a long upper tail.

## Learn more

- [Documentation site](https://descriptr.rsquaredacademy.com)
- Vignettes:
  - [Continuous
    Data](https://descriptr.rsquaredacademy.com/articles/continuous-data.html)
  - [Categorical
    Data](https://descriptr.rsquaredacademy.com/articles/categorical-data.html)
  - [Visualization](https://descriptr.rsquaredacademy.com/articles/visualization.html)
- [NEWS](https://descriptr.rsquaredacademy.com/news/index.html)

## Getting help and contributing

**Help:** open an
[issue](https://github.com/rsquaredacademy/descriptr/issues) with a
minimal reproducible example, built with
[reprex](https://reprex.tidyverse.org/).

**Contributing:** read the [contributing
guide](https://github.com/rsquaredacademy/descriptr/blob/develop/.github/CONTRIBUTING.md).

**Code of Conduct:** Please note that the descriptr project is released
with a [Contributor Code of
Conduct](https://descriptr.rsquaredacademy.com/CONDUCT.html). By
contributing to this project, you agree to abide by its terms.

**Citation:** run `citation("descriptr")`. The [authors
page](https://descriptr.rsquaredacademy.com/authors.html) lists the
package authors.

<div data-rsa-signup="" data-site="descriptr.rsquaredacademy.com"
data-privacy-url="https://www.rsquaredacademy.com/privacy-policy.html">

</div>
