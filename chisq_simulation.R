# MA 320 Project 5: Chi-Square Derived from Z
# Applied simulation questions
#   1. Sum of k squared standard normals vs. chi-square(k) density
#   2. (n - 1) S^2 / sigma^2 vs. chi-square(n - 1) density

set.seed(320)
N <- 10000   # number of simulated data points per case

par(mfrow = c(2, 3))

# Part 1: sum of k squared standard normals
ks <- c(1, 3, 10)
summary1 <- data.frame()

for (k in ks) {
  z <- matrix(rnorm(N * k), nrow = N, ncol = k)  # N rows, k standard normals each
  x <- rowSums(z^2)                              # Z1^2 + ... + Zk^2

  hist(x, breaks = 50, freq = FALSE,
       main = paste("Sum of", k, "squared Z's"), xlab = "x")
  curve(dchisq(x, df = k), from = 0.05, add = TRUE, col = "red", lwd = 2)

  summary1 <- rbind(summary1,
                    data.frame(k = k, sim_mean = mean(x), theory_mean = k,
                               sim_var = var(x), theory_var = 2 * k))
}

#Part 2: (n - 1) S^2 / sigma^2
ns <- c(5, 10, 20)
mu <- 10
sigma <- 2
summary2 <- data.frame()

for (n in ns) {
  stat <- replicate(N, {
    s <- rnorm(n, mean = mu, sd = sigma)
    (n - 1) * var(s) / sigma^2
  })

  hist(stat, breaks = 50, freq = FALSE,
       main = paste0("(n-1)S^2/sigma^2, n = ", n), xlab = "x")
  curve(dchisq(x, df = n - 1), add = TRUE, col = "red", lwd = 2)

  summary2 <- rbind(summary2,
                    data.frame(n = n, sim_mean = mean(stat), theory_mean = n - 1,
                               sim_var = var(stat), theory_var = 2 * (n - 1)))
}

#Simulated vs. theoretical mean and variance
print(round(summary1, 3))
print(round(summary2, 3))
