## **Group: I worked with Hana.**

### Part I:

    library(readxl)

We must develop and implement a method to determine whether or not our
tampered dice is fair or not. Let us start by looking at our
experimental roll data:

    data <- read_excel("dice_data.xlsx")
    data

    ## # A tibble: 20 × 2
    ##    rolls rolls_result
    ##    <dbl>        <dbl>
    ##  1     1            6
    ##  2     2            5
    ##  3     3            6
    ##  4     4            3
    ##  5     5            4
    ##  6     6            2
    ##  7     7            1
    ##  8     8            6
    ##  9     9            6
    ## 10    10            4
    ## 11    11            2
    ## 12    12            1
    ## 13    13            3
    ## 14    14            6
    ## 15    15            5
    ## 16    16            6
    ## 17    17            4
    ## 18    18            5
    ## 19    19            1
    ## 20    20            6

    sum(data$rolls_result == 6)

    ## [1] 7

We can see that there were 7 sixes rolled.

    how_many_rolls <- 20

    # for first time
    lots_of_sim_rolls <- sample(1:6,how_many_rolls, replace = TRUE)

    # do 100 more simulations
    for (indx in 1:100) {
      sim_rolls <- sample(1:6,how_many_rolls, replace = TRUE)
      lots_of_sim_rolls <- data.frame(lots_of_sim_rolls,sim_rolls)
    }

Taking some stats of these simulations we can find the mean and the
standard deviation of that mean.

    mean(colMeans(lots_of_sim_rolls))

    ## [1] 3.533168

    sd(colMeans(lots_of_sim_rolls))

    ## [1] 0.3860231

Now going back to our experimental rolls we can find the mean value of
the rolls.

    mean(data$rolls_result)

    ## [1] 4.1

We can see that the mean value is higher than in our theoretical
simulation. Now to quantify how fair this tempered dice is, let us see
how many standard deviations it is away from the mean of the fair
simulations.

    (mean(data$rolls_result) - mean(colMeans(lots_of_sim_rolls))) / (sd(colMeans(lots_of_sim_rolls)))

    ## [1] 1.468388

Using this we can compute the confidence level and p value.

    z <- 1.77531

    confidence <- 2 * pnorm(z) - 1
    confidence

    ## [1] 0.9241533

    z <- 1.77531

    p_value <- 2 * (1 - pnorm(abs(z)))
    p_value

    ## [1] 0.07584672

**So our, way to test this is that we will say that if the mean value is
at least 2 standard deviations above the mean value of our simulation of
100 rolls, it is unfair. This gives us a 95.5% confidence level. Since,
we are only approximately 1.775 standard deviations above the mean value
of our simulation, we cannot conclude that our dice is unfair under our
criteria. We have a confidence level of approximately 92.4% which is a
decent confidence level but not ideal.**
