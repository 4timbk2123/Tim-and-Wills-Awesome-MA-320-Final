# MA 320 Project 5: Chi-Square Derived from Z
# Applied simulation questions
#   1. Sum of k squared standard normals vs. chi-square(k) density
#   2. (n - 1) S^2 / sigma^2 vs. chi-square(n - 1) density

set.seed(320)                # fix the random number seed so every run gives the same results
N <- 10000                   # number of simulated data points

par(mfrow = c(2, 3))         # split the plot window into 2 rows and 3 columns (one panel per histogram)

# Part 1: sum of k squared standard normals
ks <- c(1, 3, 10)            # the degrees of freedom k to try
summary1 <- data.frame()     # empty table that will hold the simulated and theoretical moments

for (k in ks) {                                        # repeat the simulation for each value of k
  z <- matrix(rnorm(N * k), nrow = N, ncol = k)        # draw N*k standard normals, arranged as N rows of k each
  x <- rowSums(z^2)                                    # square every value and add across each row: Z1^2 + ... + Zk^2

  hist(x, breaks = 50, freq = FALSE,                   # histogram of the N sums, scaled as a density (area = 1)
       main = paste("Sum of", k, "squared Z's"), xlab = "x")  # panel title and x-axis label
  curve(dchisq(x, df = k), from = 0.05, add = TRUE, col = "red", lwd = 2)  # overlay the chi-square(k) density in red
                                                                           # (starts at 0.05 because the k = 1 density is infinite at 0)

  summary1 <- rbind(summary1,                          # add one row for this k to the summary table
                    data.frame(k = k, sim_mean = mean(x), theory_mean = k,       # simulated mean vs. theory mean k
                               sim_var = var(x), theory_var = 2 * k))           # simulated variance vs. theory variance 2k
}                                                      # end of the loop over k

# Part 2: (n - 1) S^2 / sigma^2
ns <- c(5, 10, 20)           # sample sizes n to try
mu <- 10                     # population mean of the normal distribution we sample from
sigma <- 2                   # population standard deviation (so sigma^2 = 4)
summary2 <- data.frame()     # empty table that will hold the simulated and theoretical moments

for (n in ns) {                                        # repeat the simulation for each sample size n
  stat <- replicate(N, {                               # do the following N times and keep each result
    s <- rnorm(n, mean = mu, sd = sigma)               # draw one sample of size n from N(mu, sigma^2)
    (n - 1) * var(s) / sigma^2                         # compute (n - 1) S^2 / sigma^2 for that sample
  })                                                   # stat is now a vector of N simulated values

  hist(stat, breaks = 50, freq = FALSE,                # histogram of the N statistics, scaled as a density
       main = paste0("(n-1)S^2/sigma^2, n = ", n), xlab = "x")  # panel title and x-axis label
  curve(dchisq(x, df = n - 1), add = TRUE, col = "red", lwd = 2)  # overlaying the chi-square(n - 1) density in red

  summary2 <- rbind(summary2,                          # add one row for this n to the summary table
                    data.frame(n = n, sim_mean = mean(stat), theory_mean = n - 1,   # simulated mean vs. theory n - 1
                               sim_var = var(stat), theory_var = 2 * (n - 1)))      # simulated variance vs. theory 2(n - 1)
}                                                      # end of the loop over n

# Simulated vs. theoretical mean and variance
print(round(summary1, 3))    # print the Part 1 table, rounded to 3 decimals
print(round(summary2, 3))    # print the Part 2 table, rounded to 3 decimals

# Tables for the report
table1 <- round(summary1, 3)                           # copy of the Part 1 results, rounded to 3 decimals
colnames(table1) <- c("k", "Simulated mean", "Theory: k",          # rename the columns to match
                      "Simulated variance", "Theory: 2k")          # the first table in the report
print(table1, row.names = FALSE)                       # show the table without R's row numbers

table2 <- round(summary2, 3)                           # copy of the Part 2 results, rounded to 3 decimals
colnames(table2) <- c("n", "Simulated mean", "Theory: n-1",        # rename the columns to match
                      "Simulated variance", "Theory: 2(n-1)")      # the second table in the report
print(table2, row.names = FALSE)                       # show the table without R's row numbers


