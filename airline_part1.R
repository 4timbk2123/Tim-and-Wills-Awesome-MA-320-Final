# MA 320 Project 5: Airline delay data

# Read in the 2023 and 2024 airline delay data
d23 <- read.csv("Airline_Delay_Cause.csv")
d24 <- read.csv("Airline_Delay_Cause2024.csv")

# Pick the columns for the five delay causes (number of delayed flights),
# and give them nicer names for the tables and graphs
causes <- c("carrier_ct", "weather_ct", "nas_ct", "security_ct", "late_aircraft_ct")
labels <- c("Carrier", "Weather", "NAS", "Security", "Late Aircraft")

# Part 1: Goodness-of-fit test (did the causes change from 2023 to 2024?)
# H0: 2024 delays follow the 2023 proportions

# Add up the delays for each cause in each year. Blank rows are skipped, and
# totals are rounded because BTS splits some delays between several causes.
count23 <- round(colSums(d23[causes], na.rm = TRUE))
count24 <- round(colSums(d24[causes], na.rm = TRUE))

# Turn the counts into proportions of each year's total
p23 <- count23 / sum(count23)
p24 <- count24 / sum(count24)

# Run the test: compare the 2024 counts to what the 2023 proportions predict
gof <- chisq.test(count24, p = p23)
gof

# Table of observed counts, expected 2024 counts, and percents for each cause
data.frame(cause = labels, count23, count24, expected24 = round(gof$expected),
           pct23 = round(100 * p23, 2), pct24 = round(100 * p24, 2),
           row.names = NULL)

# Bar graph with the 2023 and 2024 percents side by side for each cause
barplot(100 * rbind(p23, p24), beside = TRUE, names.arg = labels,
        col = c("gray", "steelblue"), legend.text = c("2023", "2024"),
        args.legend = list(x = "top"), ylim = c(0, 40),
        ylab = "Percent of delays", main = "Delay Causes: 2023 vs. 2024")


# Combine 2023 and 2024 to test Airline vs Delay independence
library(dplyr)

d2324Total <- bind_rows(
  "2023" = d23,
  "2024" = d24,
  .id = "year"
)


############## Chi squared test to test independence

# Calculate the total delayed and not-delayed counts for each airline

carrier_summary <- d2324Total %>%
  group_by(carrier_name) %>%
  summarise(
    Delayed = sum(arr_del15, na.rm = TRUE),
    Total_Flights = sum(arr_flights, na.rm = TRUE)
  ) %>%
  mutate(
    Not_Delayed = Total_Flights - Delayed
  )

print(carrier_summary)


# create the contingency table

delay_matrix <- as.matrix(carrier_summary[, c("Delayed", "Not_Delayed")])
rownames(delay_matrix) <- carrier_summary$carrier_name

print(delay_matrix)


# Run the chi-square test of independence

chisq.test(delay_matrix, correct = FALSE)


# Calculate the expected delay to find which airline differed
# Expected = ((Row total)(Column total)) / (Main total)

Expected_example <- ((sum(delay_matrix[1, ])* sum(delay_matrix[ ,1])) / sum(delay_matrix))
Expected_example


# Calculate expected directly from the chi squared test
expectedChisq <- chisq.test(delay_matrix, correct = FALSE)$expected
expectedChisq


# Calculate the standard residual delay to find which airline differed
# Standard Residual = (Observed - Expected) / (Sqrt{Expected})

stresidualChisq <- chisq.test(delay_matrix, correct = FALSE)$stdres
stresidualChisq







