install.packages("latex2exp")
library("latex2exp")

# 31% of households own at least one cat (https://www.ukpetfood.org/industry-hub/data-statistics-/uk-pet-population-.html#survey_methodology)

# 10/22 members of the stats department own at least one cat [DATA]

# 0 = Owns 0 cats (fail)
# 1 = Owns 1 or more cats (success)
statsCats = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
              0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
              0, 0)

n <- length(statsCats)

# Could this be distributed in the same way as the general population? (ie would it be reasonable to accept that the percentage of cats owned by the statisticians in the maths department isn't unusual?)

# Modeled using a binomial distribution, where owning at least one cat counts as a success [MODEL]

# H_0 : p = 0.31 [NULL HYPOTHESIS]
# H_1 : p > 0.31 [ALTERNATE HYPOTHESIS]

# We choose our statistic to be sum(y_i) = number of people with one or more cats [STATISTIC]

# Our statistic for the statisticians cat data
s <- sum(statsCats)

# We now assume H_0 is true

# Monte Carlo simulation

N <- 10000 # Number of trials
simCats_S <- rep(NA, N) # Storage for sampled test statistics (In this case, no of people with one or more cats)
for(i in 1:N){
  simCats_Y <- rbinom(n, 1, 0.31) # Generates a sample of 22 people
  simCats_S[i] <- sum(simCats_Y) # Calculates the test statistic for that sample
}

# Plots a histogram of simCats_S (The same way as was done in the book (1.3 Monte Carlo))
hist(simCats_S, cex.axis = 1.4, cex.lab = 1.4, cex.main = 1.4, main = "Monte Carlo Simulations for \nAt Least One Cat Owned", xlab = TeX("$S_{22}$"))
abline(v = s, lty = 1:2, col = "#44AA99", lwd = 4)
legend("topright", cex = 1.4, TeX("$s_{22}$"), col = "#44AA99", lty = 1:2, lwd = 4, bty = "n")

# The p-value from our Monte Carlo trials
p_value <- mean(simCats_S >= s)

# The "true" p-value for p = 0.31 with observed s (= 10)
# pbinom(q, size, prob) = P(Y <= q), we want P(Y >= 10) = 1 - P(Y <= 9) = pbinom(q - 1, size, prob, lower.tail = FALSE)
true_p_value <- pbinom(q = s - 1, size = n, prob = 0.31, lower.tail = FALSE)

# p_value for N = 10000 trials is approx 0.11 (2sf), if we're using 5% as the "standard" value of alpha, then we can't reasonably reject H0
# So we can say that it's not unreasonable to think that the statisticians in the maths department don't own unusually many cats




