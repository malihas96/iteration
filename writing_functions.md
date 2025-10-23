writing_functions
================
Maliha Safdar
2025-10-23

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.1.4     ✔ readr     2.1.5
    ## ✔ forcats   1.0.0     ✔ stringr   1.5.1
    ## ✔ ggplot2   4.0.0     ✔ tibble    3.3.0
    ## ✔ lubridate 1.9.4     ✔ tidyr     1.3.1
    ## ✔ purrr     1.1.0     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(rvest)
```

    ## 
    ## Attaching package: 'rvest'
    ## 
    ## The following object is masked from 'package:readr':
    ## 
    ##     guess_encoding

``` r
set.seed(1)
```

### My firt function

`The best way to build up a function is to start with code you’ve written outside a function. To see how this might work, I’ll start with a simple example: the chunk below takes a sample from a normal distribution and then computes the vector of Z scores for the sample.`

``` r
x_vec = rnorm(25, mean = 5, sd = 3) # creates a random and normal distribution


(x_vec - mean(x_vec)) / sd(x_vec)
```

    ##  [1] -0.83687228  0.01576465 -1.05703126  1.50152998  0.16928872 -1.04107494
    ##  [7]  0.33550276  0.59957343  0.42849461 -0.49894708  1.41364561  0.23279252
    ## [13] -0.83138529 -2.50852027  1.00648110 -0.22481531 -0.19456260  0.81587675
    ## [19]  0.68682298  0.44756609  0.78971253  0.64568566 -0.09904161 -2.27133861
    ## [25]  0.47485186

If I want to repeat this (admittedly simple) process for lots of
samples, I might want to have a function that takes the sample as an
argument, computes the vector of Z scores in the body, and returns the
result. I define such a function below.

``` r
#write a function to compute z scores.
##function within parenthesis you write the function which is x in this case. x replaces vec_x instead below when writing equation for z-score. 

z_scores = function(x) {
  
  z = (x - mean(x)) / sd(x)
  z #you can either write return(z) or just write z by itself so that it prints out the result. The thing is that z only stays within these brackets, so will only work within this, important to write it out outside these brackets as shown below.
  
}

#let's try our function
z_scores(x = x_vec)
```

    ##  [1] -0.83687228  0.01576465 -1.05703126  1.50152998  0.16928872 -1.04107494
    ##  [7]  0.33550276  0.59957343  0.42849461 -0.49894708  1.41364561  0.23279252
    ## [13] -0.83138529 -2.50852027  1.00648110 -0.22481531 -0.19456260  0.81587675
    ## [19]  0.68682298  0.44756609  0.78971253  0.64568566 -0.09904161 -2.27133861
    ## [25]  0.47485186

``` r
num_vec = rnorm(123, mean = 14, sd = 0.4) #this is an example of giving z_scores a different vector and it will print the z_scores for that vector. num_vec in this case. 

z_scores(x = num_vec)
```

    ##   [1] -0.081744341 -0.194612097 -1.683736662 -0.559662909  0.455117165
    ##   [6]  1.520457083 -0.134583370  0.420837923 -0.079112865 -1.577634103
    ##  [11] -0.488142394 -0.464695432 -0.085350810  1.227543833  0.846078054
    ##  [16] -0.204496233 -0.305101032  0.771095769  0.612212658 -0.798163530
    ##  [21] -0.819385058  0.394690021  0.852144795 -0.145407889  0.979630271
    ##  [26]  0.432654224 -0.711271337  0.368120143 -1.297129935  1.604648209
    ##  [31]  2.224525070 -0.434041701 -1.200612847  0.626998427 -0.171124035
    ##  [36]  2.701533766 -0.062618670  0.762914927  0.013529800 -0.859901958
    ##  [41]  0.195616797 -2.062208944  1.641488162  0.155370655  2.442195532
    ##  [46]  0.520310083 -0.822161006  0.673436546 -1.076001315 -1.437859997
    ##  [51]  0.311867375 -0.520187718 -0.016929523  0.066006646 -0.685785015
    ##  [56] -0.662170900 -0.171264472  1.315944818 -1.743546414  0.654433826
    ##  [61]  0.358868786  1.185727465 -0.362654746  0.400846986  0.284295081
    ##  [66] -0.632558769  1.349670133  1.295918118  0.774776546  1.778830257
    ##  [71]  0.614277374 -1.463859728 -0.667376417 -1.404995372 -0.554284424
    ##  [76] -0.720716302  0.029512894 -1.049755643  0.160778602 -0.759466481
    ##  [81]  1.983185406  0.793455001  1.012546668  0.416889911  1.886801133
    ##  [86] -0.738121825 -0.540971434  1.603808538 -0.755063181 -0.253029863
    ##  [91] -0.463017112 -0.380557605 -0.334263490  0.541462916 -0.218999407
    ##  [96] -0.591153442  1.502744723 -0.261182000 -0.221520297 -0.131642410
    ## [101]  0.788878574 -0.101489381 -0.060800144 -0.790128544 -0.385401556
    ## [106]  0.049947487 -0.685075579  0.583712250 -1.737688563  0.328980554
    ## [111] -1.758135810 -0.359022072 -0.616432520 -0.756646832 -0.082614107
    ## [116] -2.186100013  1.314241968 -1.903681404 -0.543106864 -1.281906403
    ## [121] -0.868447200  2.345433094  0.001518412

I can try this with a few samples and confirm that it works. I should
also try to think of ways this code might break; the attempts below try
a variety of inputs to see what happens.

``` r
#Let's break our function

z_scores(3)
```

    ## [1] NA

``` r
z_scores("my name is jeff")
```

    ## Warning in mean.default(x): argument is not numeric or logical: returning NA

    ## Error in x - mean(x): non-numeric argument to binary operator

``` r
z_scores(iris)
```

    ## Warning in mean.default(x): argument is not numeric or logical: returning NA

    ## Warning in Ops.factor(left, right): '-' not meaningful for factors

    ## Error in is.data.frame(x): 'list' object cannot be coerced to type 'double'

``` r
z_scores(sample(c(TRUE, FALSE), 25, replace = TRUE))
```

    ##  [1] -1.4282857  0.6721344 -1.4282857 -1.4282857  0.6721344  0.6721344
    ##  [7]  0.6721344  0.6721344  0.6721344  0.6721344 -1.4282857 -1.4282857
    ## [13] -1.4282857 -1.4282857  0.6721344  0.6721344  0.6721344  0.6721344
    ## [19]  0.6721344  0.6721344  0.6721344  0.6721344  0.6721344 -1.4282857
    ## [25]  0.6721344

These all did something I didn’t want, but only two returned errors. To
avoid behavior you don’t want (i.e. to “fail noisily and as soon as
possible”) we’ll add some checks on the argument values using
conditional statements.

``` r
z_scores = function(x) {
  
  if (!is.numeric(x)) {
    stop("Argument x should be numeric")
  } else if (length(x) == 1) {
    stop("Z scores cannot be computed for length 1 vectors")
  }
  
  z = mean(x) / sd(x)
  
  z
}
```

Fantastic – we have a pretty solid function for computing Z scores!

### Multiple outputs

In some cases it might be better to return the mean and standard
deviation instead of the Z scores. A first option is to store each of
the values in a named list, and to return that list. (We’ll talk more
about lists in iteration and listcols.)

``` r
mean_and_sd = function(x) {
  
  if (!is.numeric(x)) {
    stop("Argument x should be numeric")
  } else if (length(x) == 1) {
    stop("Cannot be computed for length 1 vectors")
  }
  
  mean_x = mean(x, na.rm = TRUE)
  sd_x = sd(x, na.rm = TRUE)

  c(mean_x, sd_x) # Jeff does not like this type of output so use the one below (next data chunk) instead
  
  list(mean = mean_x, 
       sd = sd_x)
}
```

Alternatively, we might store values in a data frame.

``` r
mean_and_sd = function(x) {
  
  if (!is.numeric(x)) {
    stop("Argument x should be numeric")
  } else if (length(x) == 1) {
    stop("Cannot be computed for length 1 vectors")
  }
  
  mean_x = mean(x)
  sd_x = sd(x)

  tibble(
    mean = mean_x, 
    sd = sd_x
  )
}
```

### Make up data…

let’s simulate some data

``` r
sim_data = tibble(
  x = rnorm(30, mean = 3, sd = 2)
)

sim_data |> 
  summarize(
    mu_hat = mean(x), # we use mu_hat when estimating population mean
    sigma_hat = sd(x) # we use sigma_hat when estimating population standard deviation
  )
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   3.06      1.96

``` r
#each time you run the code, a different mu_hat and sigma_hat is acheived because its a random normal distribution.
```

### Write a function to do simulations.

the inputs are

- `n_subj` is number of subjects
- `mu` is the true mean
- `sigma` is the true sd

`Functions simulates data from a normal and computes sample mean and sd.`

``` r
sim_mean_sd = function(n_subj = 30, mu = 3, sigma = 2) {
  
  #in the code below, instead of numerical values, the variable name is used. As seen below.
  
  sim_data = tibble(
    x = rnorm(n = n_subj, mean = mu, sd = sigma),
  )
  
  sim_data |> 
    summarize(
      mu_hat = mean(x),
      sigma_hat = sd(x)
    )
}
```

Now we will run this function.

``` r
sim_mean_sd()
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   3.40      2.04

``` r
#change the number of subjects, vary the mean or sd

sim_mean_sd(n_subj = 300)
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   3.03      2.07

``` r
sim_mean_sd(mu = 48,50)
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   47.8      1.92

``` r
# if only a number is added then it will use that number for the first argument which is mu_hate in this case

sim_mean_sd(50)
```

    ## # A tibble: 1 × 2
    ##   mu_hat sigma_hat
    ##    <dbl>     <dbl>
    ## 1   2.54      1.99
