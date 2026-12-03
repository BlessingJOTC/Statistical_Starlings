# --- Notes about how R works ---

# vec1 <- vec1 + num1 adds num1 to each element in vec1

# vec1[vec2] stores a vector where each number in the vector is
# vec1[vec2_i] for i = 1 to length(vec2)

# -----

# --- 1.1 Simulation ---

# Our data/observations
# 30 coin flips
# Decide if the coin is fair just from this
data <- c("H", "T", "H", "H", "H", "T", "T", "H", "T", "T",
          "H", "H", "H", "T", "T", "H", "H", "H", "H", "T",
          "H", "H", "H", "T", "H", "H", "T", "H", "T", "T")

# Flip a fair coin 30 times and see what happens

# 1 trial, 1 successful outcome, 0.5 probability
# n = 1, k = 1, p = 0.5
rbinom(1,1,0.5)

# Flips a coin, the + 1 is because it's base 1, not 0
c("H", "T")[rbinom(1,1,0.5) + 1]

# Flips a coin 30 times
sim <- c("H", "T")[rbinom(30,1,0.5) + 1]

# Some statistics are better than other statistics
# These below are good statistics (examples of bad ones are in the book)

# Number of heads in the data and in our simulation

# Randomness - Chaotic dynamics of coin flipping
# We want to make an inference about this statistic (Is the coin fair?)
heads_Data <- sum(data == "H")
# Randomness - Simulation from pseudo-random numbers
# # Acknowledge by saying that the simulated data is from a model
# # Could have chosen a more elaborate model
# # "No model is perfect, but this one seems good enough to be useful"
# We know this coin is fair
heads_Sim <- sum(sim == "H")
c(data = heads_Data, sim = heads_Sim)

# General idea is we now need to simulate more sets of 30 coins

# -----

# --- 1.2 Notation and nomenclature

y <- as.numeric(data == "H")
n <- length(y)
sim_Y <- as.numeric(sim == "H")

# Nothing wrong with intuition as a basis for deciding a statistic,
# but it also doesn't hurt to have statistical reasoning behind it too

# Statistics (sum(y_i) = number of heads)
s <- sum(y)
sim_S <- sum(sim_Y)
c(s = s, sim_S = sim_S, n = n)

# h_0 : theta = 0.5 - Null hypothesis ("what if the coin is fair")
# h_1 : theta =! 0.5 - Alternative hypothesis

# For a fair coin flip, we expect s_n =  n/2 (15/30 flips)

# Algorithm 1.1 in the book

# s_n is sometimes referred to as the test statistic

# Focuses: observed data, model, null hypothesis H_0 and statistic s_n
# Must have these four "ingredients" before you can get started

# All statistical tests involve comparing the observed value of the
# statistic s_n (calculated on the actual data), to the distribution
# of possible values S_n under the null

# -----

# --- 1.3 Monte Carlo ---

# Number of Monte Carlo "trials"
N <- 10000
# Storage for sampled test statistics (In this case, no of heads)
sim_S <- rep(NA, N)
# Each Monte Carlo trial
for(i in 1:N){
  # Generates n (= 30) coin flips
  sim_Y <- rbinom(n, 1, 0.5)
  # Calculates the test statistic
  sim_S[i] <- sum(sim_Y)
}

# Histograms are generally good to inspect samples from a distribution

# Plots a histogram of sim_S
# main = main title
hist(sim_S, main = "")
# Plots the lines on the histogram
# ?par for more info about different graphics options
# v = x value(s) for vertical line(s), lty = line type, col = colour, lwd = line width
abline(v = c(s, n-s), lty = 1:2, col = 2, lwd = 2)
# Adds a legend to the histogram
# bty = determines the type of box that is drawn about plots
legend("topright", c("s", "reflect"), col = 2, lty = 1:2, lwd = 2, bty = "n")

# The position of the red line (s_n) is not atypical under the
# sampling distribution for S_n derived from the null hypothesis
# ie flipping a fair coin n = 30 times gives rise to s_30 = 18 heads
# regularly, which means it isn't a rare occurence

# Therefore we can't "reject" the hypothetical "what if" that the
# actual observational data y_1,...,y_n could have been generated
# from conditions described by the assumed (Bernoulli model) data
# generating mechanism under H_0

# p-value - the probability of observing a more extreme s_n under H_0

# We can approximate a p-value by taking the proportion of "how many
# bigger over how many total"
# As N -> infinity, this p-value becomes exact

p_value <- mean(sim_S >= s) # Same as sum(sim_S >= s)/N or count/total
p_value

# Usually statisticians use 5% as the threshold of delimiting rare
# from typical
# If the p-value is not less than 5% then we can't reject the null

# alpha = 0.05 in this case, and alpha controls the Type I error

# We chose a two-sided test (H_1 =! 0.5), but our p-value currently
# only focuses on the "greater" side of the sampling distribution,
# which is a one-sided/tailed test

# We saw more heads than would be expected under the null, but it
# just as easily could have been more tails
# This relates to the dashed line on the histogram - its value
# corresponds to n - s heads or s tails

p_values <- c(right = mean(sim_S >= s),
              left = mean(sim_S <= n - s),
              both = mean(sim_S >= s) + mean(sim_S <= n - s))
p_values

# The two-tailed value is similar, but not equivalent to two times
# the one-tailed calculation

2 * mean(sim_S >= s)

# This does not give the same p-value because our sampling
# distribution is discrete, asymmetric and composed of (way) fewer
# than N unique values

length(unique(sim_S))

# ---

