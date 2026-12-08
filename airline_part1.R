# MA 320 Project 5: Airline delay data

# Read in the 2023 and 2024 airline delay data
d23 <- read.csv("Airline_Delay_Cause2023.csv")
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