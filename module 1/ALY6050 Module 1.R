# Set seed for reproducibility
set.seed(123)

# Generate 1000 samples from N(mean=0, sd=1)
normal_data <- rnorm(n = 1000, mean = 0, sd = 1)
sd(normal_data)
var(normal_data)
mean(normal_data)
# Plot histogram
hist(normal_data, main = "Normal Distribution", col = "lightblue", breaks = 30)

set.seed(123)

# Generate 1000 samples between min=0 and max=1
uniform_data <- runif(n = 1000, min = 0, max = 1)

# Plot histogram
hist(uniform_data, main = "Uniform Distribution", col = "salmon", breaks = 20)
set.seed(123)

# Generate 1000 samples with lambda=5 (average rate)
poisson_data <- rpois(n = 1000, lambda = 5)

# Plot barplot (discrete distribution)
barplot(table(poisson_data), main = "Poisson Distribution (lambda=5)", col = "lightgreen")
set.seed(123)

# Generate 1000 samples (10 trials each with p=0.5)
binomial_data <- rbinom(n = 1000, size = 10, prob = 0.5)
dbinom(3, size = 10, prob = 0.5)

# Plot barplot (discrete distribution)
barplot(table(binomial_data), main = "Binomial Distribution (n=10, p=0.5)", col = "gold")
# Install and load the 'triangle' package (uncomment if needed)
# install.packages("triangle")
library(triangle)

set.seed(123)

# Generate 1000 samples between a=0, b=1, mode c=0.5
triangular_data <- rtriangle(n = 1000, a = 0, b = 1, c = 0.5)

# Plot histogram
hist(triangular_data, main = "Triangular Distribution (0,1,0.5)", col = "orchid", breaks = 20)
# Observed frequencies
observed_colors <- c(30, 25, 20, 25)

# Expected frequencies (equal preference)
expected_colors <- rep(25, 4)

# Chi-Square Test
chisq_test_colors <- chisq.test(observed_colors, p = rep(1/4, 4))

# Print results
print(chisq_test_colors)
