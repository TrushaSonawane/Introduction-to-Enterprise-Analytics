#Author: Trusha S
#Created: 2025-02-21
#Last Edited: 2025-02-25
#Class: ALY6050

cat("\014") # clears console
rm(list = ls()) # clears global environment
try(dev.off(dev.list()["RStudioGD"]), silent = TRUE) # clears plots
try(p_unload(p_loaded(), character.only = TRUE), silent = TRUE) #clears packages
options(scipen = 100) # disables scientific notation for entire R session
# 
# # Loading the necessary packages 
# library(pacman)
# p_load(tidyverse)

# WINNER: Decided by best of three games

p_brs <- 0.6 # Red Sox win probability at home (Boston) = 0.6
p_nyy <- 0.57 # Yankees win probability at home (New York)= 0.57

p_a_brs <- 1 - p_nyy # Red Sox win probability at away (New York) = 0.43
p_a_nyy <- 1 - p_brs # Yankees win probability at away (Boston) = 0.4

win_amt <- 500 # Bet winning amount: $500
lose_amt <- -520 # Bet losing amount: -$520

################################################################################
# PART 1:
# BOSTON -> NEW YORK -> (if necessary) BOSTON
################################################################################
# (i) Probability that the Red Sox will win the series

# Winning scenarios -
# a) Win in 2 games: P(W,W)
# b) Win in 3 games: P(W,L,W)  
# c) Win in 3 games: P(L,W,W)

# Computing the above winning probabilities
p_ww <- p_brs * p_a_brs
p_wlw <- p_brs * (1 - p_a_brs) * p_brs
p_lww <- (1 - p_brs) * p_a_brs * p_brs

# Probability that the Red Sox will win the series
p_brs_win <- p_ww + p_wlw + p_lww
print(paste("Probability Red Sox win the series:", p_brs_win))

# (ii) Theoretical Probability Distribution of Net Winnings

# Each outcomes associated with winnings($) are as follows
# Winnings
wlw <- (win_amt+lose_amt+win_amt) #$480
lww <- (lose_amt+win_amt+win_amt) #$480
# Since both winnings are same we will include only one to avoid collapse of categories during factor
winnings <- c((2*win_amt), wlw, (2 * lose_amt))
# Confirming whether all possibilities are covered (is yes the sum should be 1)
sum_of_probabilities <- sum(p_ww, p_wlw , p_lww, 1 - p_brs_win)
sum_of_probabilities # Equals to 1
# Since the winnings are same we combine the probabilities
# Winnings Probability
winnings_probability <- c(p_ww,(p_wlw + p_lww), (1 - p_brs_win))

# Expected Value (Mean)
E_X <- sum(winnings * winnings_probability)

# Standard Deviation
var_X <- sum(winnings_probability * (winnings - E_X)^2)
sd_X <- sqrt(var_X)

print(paste("Theoretical Expected value of net winnings:", E_X))
print(paste("Theoretical Standard deviation of net winnings:", sd_X))

# (iii) Simulating 10,000 different 3 game series 
set.seed(123)
n_sim <- 10000

# Simulation function:

# Simulate Game 1 (Boston Home)
# Win = 1 with probability p_brs
# Lose = 0 with probability 1 - p_brs

# Simulate Game 2 (New York Away)
# If Game 1 was a win, simulate Game 2.
# If Red Sox win Game 2 -> Series Ends (Winnings = $1000)
# If Red Sox lose Game 2 -> Move to Game 3.

# Simulate Game 3 (Boston Home, if needed)
# If Red Sox win Game 3 -> Winnings = $480
# If Red Sox lose Game 3 -> Winnings = -$1040

simulate_series <- function() {
  # Simulate Game 1 (Boston)
  game1 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
  
  # If Red Sox win Game 1, simulate Game 2 (New York)
  if (game1 == "W") {
    game2 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
    
    # If Red Sox win both games, they win the series (WW)
    if (game2 == "W") return(2 * win_amt)  # Winnings = $1000
    
    # If they lose Game 2, move to Game 3 (Boston)
    game3 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
    
    # If they win Game 3 (WLW), winnings = 480, else they lose (-1040)
    return(ifelse(game3 == "W", wlw, 2 * lose_amt))
  } 
  
  # If Red Sox lose Game 1, simulate Game 2 (New York)
  game2 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
  
  # If they lose both (LL), they lose the series (-1040)
  if (game2 == "L") return(2 * lose_amt) # Winnings = -$1040
  
  # If they win Game 2, move to Game 3 (Boston)
  game3 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
  
  # If they win Game 3 (LWW), winnings = 480, else they lose (-1040)
  return(ifelse(game3 == "W",  lww, 2 * lose_amt))
}

# Running the simulation 10,000 times
sim_winnings <- replicate(n_sim, simulate_series())

# Computing the Simulation statistics-
# Expected Value (Mean)
E_Y <- mean(sim_winnings)
# Standard Deviation
sd_Y <- sd(sim_winnings)
# Standard Error
se_Y <- sd_Y / sqrt(n_sim)

# Computing the 95% Confidence Interval 
ci <- E_Y + c(-1.96, 1.96) * se_Y

# Displaying the results
list(Mean_of_X = E_X, Mean_of_Y = E_Y, conf_interval = ci)

# (iv) Chi-Square Goodness-of-Fit test
# a)Null & Alternative Hypothesis
# Null Hypothesis (H0): The simulated distribution does not differ from the theoretical distribution.
# Alternative Hypothesis (H1): The simulated distribution differs from the theoretical distribution.
# b) Critical Value
# α = 0.05
# Degree of freedoms: 2
# Critical Value: 5.991
# c) Test Statistic
# Observed and Expected frequencies
# Frequency Distribution of Simulated Winnings (Y)
observed_freq <- table(factor(sim_winnings, levels = winnings))
# Theoretical Probabilities for Winnings
expected_freq <- c(
  n_sim * p_ww, 
  n_sim * (p_wlw + p_lww),  # Combining probabilities since they have the same winnings
  n_sim * (1 - p_brs_win)
)
# Chi-Square Goodness of fit test
chisq_test <- chisq.test(x = observed_freq, p = expected_freq / n_sim, rescale.p = TRUE)

# Displaying the results
chisq_test
list(Chi_Square_Statistic = chisq_test$statistic, P_Value = chisq_test$p.value)
# X-squared = 1.101
# p-value = 0.5767
# d) Interpretation
# Chi-Square Value (1.101) > Critical Value (5.991)
# p-value (0.5767) < α (0.05)
# e) Conclusion:
# Since p-value (0.5767) is less than α = 0.05 &
# Chi-squared value (1.101) is greater than the critical value (5.991);
# we fail to reject the Null Hypothesis, due to lack of evidence. 



# PART 2:
# NEW YORK -> BOSTON ->(if necessary) NEW YORK
# WINNER: Decided by best of three games


# (i) Probability that the Red Sox will win the series

# Winning scenarios -
# a) Win in 2 games: P(W,W)
# b) Win in 3 games: P(W,L,W)  
# c) Win in 3 games: P(L,W,W)

# Computing the above winning probabilities for this sequence:
# a)
p_ww_nbn <- p_a_brs * p_brs
# b)
p_wlw_nbn <- p_a_brs * (1 - p_brs) * p_a_brs
# c)
p_lww_nbn <- (1 - p_a_brs) * p_brs * p_a_brs

# Probability that the Red Sox will win the series
p_brs_win_nbn <- p_ww_nbn + p_wlw_nbn + p_lww_nbn
print(paste("Probability Red Sox win the series (nbn):", p_brs_win_nbn))

# (ii) Theoretical Probability Distribution of Net Winnings

# Each outcomes associated with winnings($) are as follows
wlw_nbn <- (win_amt+lose_amt+win_amt) #$480
lww_nbn <- (lose_amt+win_amt+win_amt) #$480
# Since both winnings are same we will include only one to avoid collapse of categories during factor
winnings_nbn <- c((2*win_amt), wlw_nbn, (2 * lose_amt))
# Confirming whether all possibilities are covered (is yes the sum should be 1)
sum_of_probabilities_nbn <- sum(p_ww_nbn, p_wlw_nbn, p_lww_nbn, 1 - p_brs_win_nbn)
sum_of_probabilities_nbn # Equals to 1
# Since the winnings are same we combine the probabilities
# Winnings Probability
winnings_probability_nbn <- c(p_ww_nbn, (p_wlw_nbn+ p_lww_nbn), (1 - p_brs_win_nbn))

# Expected Value (Mean)
E_X_nbn <- sum(winnings_nbn * winnings_probability_nbn)

# Standard Deviation
var_X_nbn <- sum(winnings_probability_nbn * (winnings_nbn - E_X_nbn)^2)
sd_X_nbn <- sqrt(var_X_nbn)

print(paste("Theoretical Expected value of net winnings (nbn):", E_X_nbn))
print(paste("Theoretical Standard deviation of net winnings (nbn):", sd_X_nbn))

# (iii) Simulating 10,000 different 3 game series 
set.seed(123)
n_sim <- 10000

# Simulation function for nbn:
simulate_series_nbn <- function() {
  # Simulate Game 1 (New York)
  game1 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
  
  # If Red Sox win Game 1, simulate Game 2 (Boston)
  if (game1 == "W") {
    game2 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
    
    # If Red Sox win both games, they win the series (WW)
    if (game2 == "W") return(2 * win_amt)  # Winnings = $1000
    
    # If they lose Game 2, move to Game 3 (New York)
    game3 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
    
    # If they win Game 3 (WLW), winnings = 480, else they lose (-1040)
    return(ifelse(game3 == "W", wlw_nbn, 2 * lose_amt))
  } 
  
  # If Red Sox lose Game 1, simulate Game 2 (Boston)
  game2 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
  
  # If they lose both (LL), they lose the series (-1040)
  if (game2 == "L") return(2 * lose_amt) # Winnings = -$1040
  
  # If they win Game 2, move to Game 3 (New York)
  game3 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
  
  # If they win Game 3 (LWW), winnings = 480, else they lose (-1040)
  return(ifelse(game3 == "W",  lww_nbn, 2 * lose_amt))
}

# Running the simulation 10,000 times
sim_winnings_nbn <- replicate(n_sim, simulate_series_nbn())

# Computing the Simulation statistics-
# Expected Value (Mean)
E_Y_nbn <- mean(sim_winnings_nbn)
# Standard Deviation
sd_Y_nbn <- sd(sim_winnings_nbn)
# Standard Error
se_Y_nbn <- sd_Y_nbn / sqrt(n_sim)

# Computing the 95% Confidence Interval 
ci_nbn <- E_Y_nbn + c(-1.96, 1.96) * se_Y_nbn

# Displaying the results
list(Mean_of_X = E_X_nbn, Mean_of_Y = E_Y_nbn, conf_interval = ci_nbn)

# (iv) Chi-Square Goodness-of-Fit test
# a)Null & Alternative Hypothesis
# Null Hypothesis (H0): The simulated distribution does not differ from the theoretical distribution.
# Alternative Hypothesis (H1): The simulated distribution differs from the theoretical distribution.
# b) Critical Value
# α = 0.05
# Degree of freedoms: 2
# Critical Value: 5.991
# c) Test Statistic
# Observed and Expected frequencies
# Frequency Distribution of Simulated Winnings (Y)
observed_freq_nbn <- table(factor(sim_winnings_nbn, levels = winnings_nbn))
# Theoretical Probabilities for Winnings
expected_freq_nbn <- c(
  n_sim * p_ww_nbn, 
  n_sim * (p_wlw_nbn + p_lww_nbn),  # Combining probabilities since they have the same winnings
  n_sim * (1 - p_brs_win_nbn)
)
# Chi-Square Goodness of fit test
chisq_test_nbn <- chisq.test(x = observed_freq_nbn, 
                             p = expected_freq_nbn / n_sim, 
                             rescale.p = TRUE)

# Displaying the results
chisq_test_nbn
list(Chi_Square_Statistic = chisq_test_nbn$statistic, P_Value = chisq_test_nbn$p.value)
# X-squared = 5.9481
# p-value = 0.05109
# d) Interpretation
# Chi-Square Value (5.9481) < Critical Value (5.991)
# p-value (0.05109) > α (0.05)
# e) Conclusion:
# Since p-value (0.05109) is greater than α = 0.05 &
# Chi-squared value (5.9481) is less than the critical value (5.991);
# we fail to reject the Null Hypothesis, due to lack of evidence. 


# PART 3:
# NEW YORK -> BOSTON ->(if necessary) NEW YORK
# WINNER: Decided by best of five games



# PART 3:
# BOSTON -> NEW YORK -> BOSTON -> (if necessary) NEW YORK -> (if necessary) BOSTON
# WINNER: Best of five games


# (i) Probability that the Red Sox will win the series

# Winning scenarios -
# a) Win in 3 games: WWW
p_www <- p_brs * p_a_brs * p_brs

# b) Win in 4 games
p_wwlw <- p_brs * p_a_brs * (1 - p_brs) * p_a_brs
p_wlww <- p_brs * (1 - p_a_brs) * p_brs * p_a_brs
p_lwww <- (1 - p_brs) * p_a_brs * p_brs * p_a_brs

# c) Win in 5 games
p_wwllw <- p_brs * p_a_brs * (1 - p_brs) * (1 - p_a_brs) * p_brs
p_wlwlw <- p_brs * (1 - p_a_brs) * p_brs * (1 - p_a_brs) * p_brs
p_wllww <- p_brs * (1 - p_a_brs) * (1 - p_brs) * p_a_brs * p_brs
p_lwwlw <- (1 - p_brs) * p_a_brs * p_brs * (1 - p_a_brs) * p_brs
p_lwlww <- (1 - p_brs) * p_a_brs * (1 - p_brs) * p_a_brs * p_brs

# Probability that the Red Sox will win the series
p_brs_win_5 <- p_www + p_wwlw + p_wlww + p_lwww + p_wwllw + p_wlwlw + p_wllww + p_lwwlw + p_lwlww
print(paste("Probability Red Sox win the series (best of 5):", p_brs_win_5))

# (ii) Theoretical Probability Distribution of Net Winnings

# Each outcome's associated winnings($)
winnings_5 <- c((3 * win_amt),
                (3 * win_amt + lose_amt), 
                (2 * win_amt + 2 * lose_amt), 
                (3 * lose_amt))

# Confirming whether all possibilities are covered (sum should be 1)
sum_of_probabilities_5 <- sum(p_www,
                              p_wwlw, p_wlww, p_lwww, 
                              p_wwllw, p_wlwlw, p_wllww, p_lwwlw, p_lwlww, 
                              1 - p_brs_win_5)
sum_of_probabilities_5 # Should be 1

# Winnings Probability
winnings_probability_5 <- c(
  p_www,
  (p_wwlw + p_wlww + p_lwww),
  (p_wwllw + p_wlwlw + p_wllww + p_lwwlw + p_lwlww),
  1 - p_brs_win_5
)

# Expected Value (Mean)
E_X_5 <- sum(winnings_5 * winnings_probability_5)

# Standard Deviation
var_X_5 <- sum(winnings_probability_5 * (winnings_5 - E_X_5)^2)
sd_X_5 <- sqrt(var_X_5)

print(paste("Theoretical Expected value of net winnings (best of 5):", E_X_5))
print(paste("Theoretical Standard deviation of net winnings (best of 5):", sd_X_5))

# (iii) Simulating 10,000 different 5 game series 
set.seed(123)
n_sim <- 10000

simulate_series_5 <- function() {
  # Simulate Game 1 (Boston)
  game1 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
  
  # If Red Sox win Game 1, simulate Game 2 (New York)
  if (game1 == "W") {
    game2 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
    
    # If Red Sox win both games, they win the series (WW)
    if (game2 == "W") return(3 * win_amt)  # Winnings = $1500
    
    # If they lose Game 2, move to Game 3 (Boston)
    game3 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
    
    # If they win (WLW), winnings = 1000
    if (game3 == "W") return(3 * win_amt + lose_amt)
    
    # If they lose, move to Game 4 (New York)
    game4 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
    
    # If they win (WLWLW), winnings = 480
    if (game4 == "W") return(2 * win_amt + 2 * lose_amt)
    
    # If they lose, move to Game 5 (Boston)
    game5 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
    
    # If they win (WLWLWLW), winnings = 1000, else they lose (-1560)
    return(ifelse(game5 == "W", 3 * win_amt + lose_amt, 3 * lose_amt))
  } 
  
  # If Red Sox lose Game 1, simulate Game 2 (New York)
  game2 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
  
  # If they lose both (LL), they lose the series (-1560)
  if (game2 == "L") return(3 * lose_amt) # Winnings = -$1560
  
  # If they win Game 2, move to Game 3 (Boston)
  game3 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
  
  # If they win (LWW), winnings = 1000
  if (game3 == "W") return(3 * win_amt + lose_amt)
  
  # If they lose, move to Game 4 (New York)
  game4 <- sample(c("W", "L"), 1, prob = c(p_a_brs, 1 - p_a_brs))
  
  # If they win (LWLW), winnings = 480
  if (game4 == "W") return(2 * win_amt + 2 * lose_amt)
  
  # If they lose, move to Game 5 (Boston)
  game5 <- sample(c("W", "L"), 1, prob = c(p_brs, 1 - p_brs))
  
  # If they win (LWLWLW), winnings = 1000, else they lose (-1560)
  return(ifelse(game5 == "W", 3 * win_amt + lose_amt, 3 * lose_amt))
}

# Running the simulation 10,000 times
sim_winnings_5 <- replicate(n_sim, simulate_series_5())

# Computing the Simulation statistics-
E_Y_5 <- mean(sim_winnings_5)
sd_Y_5 <- sd(sim_winnings_5)
se_Y_5 <- sd_Y_5 / sqrt(n_sim)
ci_5 <- E_Y_5 + c(-1.96, 1.96) * se_Y_5

# Displaying the results
list(Mean_of_X = E_X_5, Mean_of_Y = E_Y_5, conf_interval = ci_5)

# (iv) Chi-Square Goodness-of-Fit Test for Best of 5
# a)Null & Alternative Hypothesis
# Null Hypothesis (H0): The simulated distribution does not differ from the theoretical distribution.
# Alternative Hypothesis (H1): The simulated distribution differs from the theoretical distribution.
# b) Critical Value
# α = 0.05
# Degree of freedoms: 3
# Critical Value: 7.815
# c) Test Statistic
# Observed and Expected frequencies
# Frequency Distribution of Simulated Winnings (Y)
observed_freq_5 <- table(factor(sim_winnings_5, levels = winnings_5))
# Theoretical Probabilities for Winnings
expected_freq_5 <- c(
  n_sim * p_www, 
  n_sim *(p_wwlw + p_wlww + p_lwww), # Combining probabilities since they have the same winnings
  n_sim *(p_wwllw + p_wlwlw + p_wllww + p_lwwlw + p_lwlww),# Combining probabilities since they have the same winnings
  n_sim *(1 - p_brs_win_5)
)
# Chi-Square Goodness of fit test
chisq_test_5 <- chisq.test(x = observed_freq_5, 
                           p = expected_freq_5, 
                           rescale.p = TRUE)

# Displaying the results
chisq_test_5
list(
  Chi_Square_Statistic = chisq_test_5$statistic, 
  P_Value = chisq_test_5$p.value
)
# X-squared = 4518.8
# p-value < 0.00000000000000022
# d) Interpretation
# Chi-Square Value (4518.8) < Critical Value (7.815)
# p-value (< 0.00000000000000022) > α (0.05)
# e) Conclusion:
# Since p-value (< 0.00000000000000022) is less than α = 0.05 &
# Chi-squared value (4518.8) is greater than the critical value (7.815);
# we reject the Null Hypothesis, due to strong evidence. 
