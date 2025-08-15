# =============================================================================
# ESSENTIAL PROBABILITY DISTRIBUTIONS FOR DATA SCIENTISTS
# A Complete Guide with Formulas, Functions, and Visualizations
# =============================================================================

# Load required libraries
library(ggplot2)
library(dplyr)
library(gridExtra)
library(scales)

# Set global theme for consistent plotting
theme_set(theme_gray() + 
        theme(
        legend.position = "right", # can set legend.postion = "none" to remove legend from the plot
        plot.title = element_text(color = "#40004b", size = 30, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(color = "#a50026", size = 20, face = "bold", hjust = 0.5),
        axis.title.x = element_text(color = "#4575b4", size = 20, face = "bold", margin = margin(t = 15)),
        axis.text.x = element_text(size = 15, face = "bold"),
        axis.title.y = element_text(color = "#4575b4", size = 20, face = "bold", margin = margin(r = 15)),
        axis.text.y = element_text(size = 15, face = "bold"),
        legend.title = element_text(size = 16, face = "bold"),
        legend.text = element_text(size = 14, face = "bold")
        )
    )

############################################################
##                 DISCRETE DISTRIBUTIONS                 ##
############################################################

# =============================================================================
# 1. BERNOULLI DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Models a single trial with two outcomes: success (1) or failure (0)
# Foundation for all binary classification problems

# FORMULA:
# P(X = k) = p^k * (1-p)^(1-k)  where k ∈ {0,1}
# Mean (μ) = p
# Variance (σ²) = p(1-p)

# PARAMETERS:
# p = probability of success (0 ≤ p ≤ 1)

# R FUNCTIONS:
# dbinom(x, size=1, prob=p) - probability mass function
# rbinom(n, size=1, prob=p) - random generation

# DEMO EXAMPLE:
p_success <- 0.3
bernoulli_sample <- rbinom(1000, size = 1, prob = p_success)
bernoulli_prob <- data.frame(
  outcome = c(0, 1),
  probability = c(1 - p_success, p_success)
)

# VISUALIZATION:
plot_bernoulli <- ggplot(bernoulli_prob, aes(x = factor(outcome), y = probability)) +
  geom_col(fill = "steelblue", alpha = 0.7) +
  labs(
    title = "Bernoulli Distribution (p = 0.3)",
    subtitle = "P(X = k) = p^k * (1-p)^(1-k)  where k ∈ {0,1}",
    x = "Outcome", 
    y = "Probability"
  ) +
  scale_y_continuous(labels = percent_format())

print(plot_bernoulli)

# =============================================================================
# 2. BINOMIAL DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Counts number of successes in n independent Bernoulli trials
# Extension of Bernoulli for multiple trials

# FORMULA:
# P(X = k) = C(n,k) * p^k * (1-p)^(n-k)
# where C(n,k) = n! / (k!(n-k)!)
# Mean (μ) = np
# Variance (σ²) = np(1-p)

# PARAMETERS:
# n = number of trials
# p = probability of success in each trial

# R FUNCTIONS:
# dbinom(x, size=n, prob=p) - probability mass function
# pbinom(q, size=n, prob=p) - cumulative distribution function
# rbinom(n, size, prob) - random generation

# DEMO EXAMPLE:
n_trials <- 20
p_success <- 0.3
x_values <- 0:n_trials
binomial_data <- data.frame(
  successes = x_values,
  probability = dbinom(x_values, size = n_trials, prob = p_success)
)

# VISUALIZATION:
plot_binomial <- ggplot(binomial_data, aes(x = successes, y = probability)) +
  geom_col(fill = "darkgreen", alpha = 0.7) +
  geom_line(color = "red", size = 1) +
  labs(
    title = "Binomial Distribution (n = 20, p = 0.3)",
    subtitle = "P(X = k) = C(n,k) * p^k * (1-p)^(n-k)",
    x = "Number of Successes", 
    y = "Probability"
  ) +
  scale_x_continuous(breaks = seq(0, 20, 2))

print(plot_binomial)

# =============================================================================
# 3. POISSON DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Models count of rare events occurring in fixed time/space intervals
# Approximates binomial when n is large and p is small

# FORMULA:
# P(X = k) = (λ^k * e^(-λ)) / k!
# Mean (μ) = λ
# Variance (σ²) = λ

# PARAMETERS:
# λ (lambda) = average rate of occurrence

# R FUNCTIONS:
# dpois(x, lambda) - probability mass function
# ppois(q, lambda) - cumulative distribution function
# rpois(n, lambda) - random generation

# DEMO EXAMPLE:
lambda_rate <- 3.5
x_values <- 0:15
poisson_data <- data.frame(
  events = x_values,
  probability = dpois(x_values, lambda = lambda_rate)
)

# VISUALIZATION:
plot_poisson <- ggplot(poisson_data, aes(x = events, y = probability)) +
  geom_col(fill = "purple", alpha = 0.7) +
  geom_line(color = "orange", size = 1) +
  labs(
    title = "Poisson Distribution (λ = 3.5)",
    subtitle = "P(X = k) = (λ^k * e^(-λ)) / k!",
    x = "Number of Events", 
    y = "Probability"
  ) +
  scale_x_continuous(breaks = 0:15)

print(plot_poisson)

# =============================================================================
# 4. GEOMETRIC DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Models number of trials needed until first success
# Memoryless property: past failures don't affect future probability

# FORMULA:
# P(X = k) = (1-p)^(k-1) * p  (for k = 1, 2, 3, ...)
# Mean (μ) = 1/p
# Variance (σ²) = (1-p)/p²

# PARAMETERS:
# p = probability of success on each trial

# R FUNCTIONS:
# dgeom(x, prob) - probability mass function (x = number of failures before success)
# pgeom(q, prob) - cumulative distribution function
# rgeom(n, prob) - random generation

# DEMO EXAMPLE:
p_success <- 0.2
x_values <- 1:20
geometric_data <- data.frame(
  trial = x_values,
  probability = dgeom(x_values - 1, prob = p_success)  # R uses failures before success
)

# VISUALIZATION:
plot_geometric <- ggplot(geometric_data, aes(x = trial, y = probability)) +
  geom_col(fill = "coral", alpha = 0.7) +
  geom_line(color = "darkblue", size = 1) +
  labs(
    title = "Geometric Distribution (p = 0.2)",
    subtitle = "P(X = k) = (1-p)^(k-1) * p  (for k = 1, 2, 3, ...)",
    x = "Trial Number of First Success", 
    y = "Probability"
  ) +
  scale_x_continuous(breaks = seq(1, 20, 2))

print(plot_geometric)


##############################################################
##                 CONTINUOUS DISTRIBUTIONS                 ##
##############################################################

# =============================================================================
# 5. NORMAL (GAUSSIAN) DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Bell-shaped symmetric distribution, central to statistics
# Many natural phenomena follow normal distribution (Central Limit Theorem)

# FORMULA:
# f(x) = (1 / (σ√(2π))) * e^(-(x-μ)²/(2σ²))
# Mean (μ) = μ
# Variance (σ²) = σ²

# PARAMETERS:
# μ (mu) = mean
# σ (sigma) = standard deviation

# R FUNCTIONS:
# dnorm(x, mean, sd) - probability density function
# pnorm(q, mean, sd) - cumulative distribution function
# rnorm(n, mean, sd) - random generation

# DEMO EXAMPLE:
mu <- 0
sigma <- 1
x_values <- seq(-4, 4, length.out = 1000)
normal_data <- data.frame(
  x = x_values,
  density = dnorm(x_values, mean = mu, sd = sigma)
)

# VISUALIZATION:
plot_normal <- ggplot(normal_data, aes(x = x, y = density)) +
  geom_line(color = "blue", size = 1.2) +
  geom_area(alpha = 0.5, fill = "lightblue") +
  labs(
    title = "Normal Distribution (μ = 0, σ = 1)",
    subtitle = "f(x) = (1 / (σ√(2π))) * e^(-(x-μ)²/(2σ²))",
    x = "Value", 
    y = "Density"
  ) +
  scale_x_continuous(breaks = seq(-4, 4, 1))

print(plot_normal)

# =============================================================================
# 6. EXPONENTIAL DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Models time between events in Poisson process
# Memoryless property: future waiting time independent of past

# FORMULA:
# f(x) = λ * e^(-λx)  for x ≥ 0
# Mean (μ) = 1/λ
# Variance (σ²) = 1/λ²

# PARAMETERS:
# λ (lambda) = rate parameter

# R FUNCTIONS:
# dexp(x, rate) - probability density function
# pexp(q, rate) - cumulative distribution function
# rexp(n, rate) - random generation

# DEMO EXAMPLE:
lambda_rate <- 1.5
x_values <- seq(0, 5, length.out = 1000)
exponential_data <- data.frame(
  x = x_values,
  density = dexp(x_values, rate = lambda_rate)
)

# VISUALIZATION:
plot_exponential <- ggplot(exponential_data, aes(x = x, y = density)) +
  geom_line(color = "red", size = 1.2) +
  geom_area(alpha = 0.5, fill = "pink") +
  labs(
    title = "Exponential Distribution (λ = 1.5)",
    subtitle = "f(x) = λ * e^(-λx)",
    x = "Time", y = "Density"
  ) +
  scale_x_continuous(breaks = seq(0, 5, 0.5))

print(plot_exponential)

# =============================================================================
# 7. GAMMA DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Generalization of exponential distribution
# Models waiting time for multiple events

# FORMULA:
# f(x) = (β^α / Γ(α)) * x^(α-1) * e^(-βx)
# Mean (μ) = α/β
# Variance (σ²) = α/β²

# PARAMETERS:
# α (alpha) = shape parameter
# β (beta) = rate parameter (or θ = 1/β scale parameter)

# R FUNCTIONS:
# dgamma(x, shape, rate) - probability density function
# pgamma(q, shape, rate) - cumulative distribution function
# rgamma(n, shape, rate) - random generation

# DEMO EXAMPLE:
alpha_shape <- 2
beta_rate <- 1
x_values <- seq(0, 8, length.out = 1000)
gamma_data <- data.frame(
  x = x_values,
  density = dgamma(x_values, shape = alpha_shape, rate = beta_rate)
)

# VISUALIZATION:
plot_gamma <- ggplot(gamma_data, aes(x = x, y = density)) +
  geom_line(color = "darkgreen", size = 1.2) +
  geom_area(alpha = 0.5, fill = "lightgreen") +
  labs(
    title = "Gamma Distribution (α = 2, β = 1)",
    subtitle = "f(x) = (β^α / Γ(α)) * x^(α-1) * e^(-βx)",
    x = "Value", 
    y = "Density"
  ) +
  scale_x_continuous(breaks = seq(0, 8, 1))

print(plot_gamma)

# =============================================================================
# 8. BETA DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Bounded distribution for probabilities and proportions
# Conjugate prior for binomial distribution in Bayesian analysis

# FORMULA:
# f(x) = (Γ(α+β) / (Γ(α)Γ(β))) * x^(α-1) * (1-x)^(β-1)
# Mean (μ) = α/(α+β)
# Variance (σ²) = αβ/((α+β)²(α+β+1))

# PARAMETERS:
# α (alpha) = shape parameter 1
# β (beta) = shape parameter 2

# R FUNCTIONS:
# dbeta(x, shape1, shape2) - probability density function
# pbeta(q, shape1, shape2) - cumulative distribution function
# rbeta(n, shape1, shape2) - random generation

# DEMO EXAMPLE:
alpha_param <- 2
beta_param <- 5
x_values <- seq(0, 1, length.out = 1000)
beta_data <- data.frame(
  x = x_values,
  density = dbeta(x_values, shape1 = alpha_param, shape2 = beta_param)
)

# VISUALIZATION:
plot_beta <- ggplot(beta_data, aes(x = x, y = density)) +
  geom_line(color = "purple", size = 1.2) +
  geom_area(alpha = 0.7, fill = "lavender") +
  labs(
    title = "Beta Distribution (α = 2, β = 5)",
    subtitle = "f(x) = (Γ(α+β) / (Γ(α)Γ(β))) * x^(α-1) * (1-x)^(β-1)",
    x = "Probability", 
    y = "Density"
  ) +
  scale_x_continuous(breaks = seq(0, 1, 0.1), labels = percent_format())

print(plot_beta)

# =============================================================================
# 9. UNIFORM DISTRIBUTION
# =============================================================================

# CORE IDEA:
# All values equally likely within specified range
# Basis for random number generation and simulation

# FORMULA:
# f(x) = 1/(b-a)  for a ≤ x ≤ b, 0 otherwise
# Mean (μ) = (a+b)/2
# Variance (σ²) = (b-a)²/12

# PARAMETERS:
# a = minimum value
# b = maximum value

# R FUNCTIONS:
# dunif(x, min, max) - probability density function
# punif(q, min, max) - cumulative distribution function
# runif(n, min, max) - random generation

# DEMO EXAMPLE:
a_min <- 2
b_max <- 8
x_values <- seq(0, 10, length.out = 1000)
uniform_data <- data.frame(
  x = x_values,
  density = dunif(x_values, min = a_min, max = b_max)
)

# VISUALIZATION:
plot_uniform <- ggplot(uniform_data, aes(x = x, y = density)) +
  geom_line(color = "orange", size = 1.2) +
  geom_area(alpha = 0.5, fill = "lightyellow") +
  labs(
    title = "Uniform Distribution (a=2, b=8)",
    subtitle = "f(x) = 1/(b-a)  for a ≤ x ≤ b, 0 otherwise",
    x = "Value", 
    y = "Density"
  ) +
  scale_x_continuous(breaks = seq(0, 10, 1))

print(plot_uniform)

# =============================================================================
# 10. T-DISTRIBUTION (STUDENT'S T)
# =============================================================================

# CORE IDEA:
# Used for small sample inference when population variance unknown
# Approaches normal distribution as degrees of freedom increase

# FORMULA:
# f(x) = (Γ((ν+1)/2) / (√(νπ)Γ(ν/2))) * (1 + x²/ν)^(-(ν+1)/2)
# Mean (μ) = 0 (for ν > 1)
# Variance (σ²) = ν/(ν-2) (for ν > 2)

# PARAMETERS:
# ν (nu) = degrees of freedom

# R FUNCTIONS:
# dt(x, df) - probability density function
# pt(q, df) - cumulative distribution function
# rt(n, df) - random generation

# DEMO EXAMPLE:
df_values <- c(1, 2, 5, 30)
x_values <- seq(-4, 4, length.out = 1000)

t_data <- data.frame()
for(df in df_values) {
  temp_data <- data.frame(
    x = x_values,
    density = dt(x_values, df = df),
    df = paste("df =", df)
  )
  t_data <- rbind(t_data, temp_data)
}

# Add normal distribution for comparison
normal_comparison <- data.frame(
  x = x_values,
  density = dnorm(x_values),
  df = "Normal"
)
t_data <- rbind(t_data, normal_comparison)

# VISUALIZATION:
plot_t <- ggplot(t_data, aes(x = x, y = density, color = df)) +
  geom_line(size = 1.2) +
  labs(
    title = "t-Distribution vs Normal Distribution",
    subtitle = "f(x) = (Γ((ν+1)/2) / (√(νπ)Γ(ν/2))) * (1 + x²/ν)^(-(ν+1)/2)",
    x = "Value", y = "Density",
    color = "Distribution"
  ) +
  scale_color_manual(values = c("red", "blue", "green", "purple", "black"))

print(plot_t)

# =============================================================================
# 11. CHI-SQUARE DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Sum of squares of independent standard normal variables
# Used in goodness-of-fit tests and independence tests

# FORMULA:
# f(x) = (1 / (2^(k/2) * Γ(k/2))) * x^(k/2-1) * e^(-x/2)
# Mean (μ) = k
# Variance (σ²) = 2k

# PARAMETERS:
# k = degrees of freedom

# R FUNCTIONS:
# dchisq(x, df) - probability density function
# pchisq(q, df) - cumulative distribution function
# rchisq(n, df) - random generation

# DEMO EXAMPLE:
df_values <- c(1, 2, 3, 5, 10)
x_values <- seq(0, 15, length.out = 1000)

chisq_data <- data.frame()
for(df in df_values) {
  temp_data <- data.frame(
    x = x_values,
    density = dchisq(x_values, df = df),
    df = paste("df =", df)
  )
  chisq_data <- rbind(chisq_data, temp_data)
}

# VISUALIZATION:
plot_chisq <- ggplot(chisq_data, aes(x = x, y = density, color = df)) +
  geom_line(size = 1.2) +
  labs(
    title = "Chi-Square Distribution",
    subtitle = "f(x) = (1 / (2^(k/2) * Γ(k/2))) * x^(k/2-1) * e^(-x/2)",
    x = "Value", y = "Density",
    color = "Degrees of Freedom"
  ) +
  scale_color_brewer(type = "qual", palette = "Set1")

print(plot_chisq)

# =============================================================================
# 12. F-DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Ratio of two chi-square distributions
# Used in ANOVA and regression analysis

# FORMULA:
# f(x) = (Γ((ν₁+ν₂)/2) / (Γ(ν₁/2)Γ(ν₂/2))) * (ν₁/ν₂)^(ν₁/2) * x^(ν₁/2-1) * (1+(ν₁/ν₂)x)^(-(ν₁+ν₂)/2)
# Mean (μ) = ν₂/(ν₂-2) (for ν₂ > 2)
# Variance (σ²) = complex formula involving ν₁ and ν₂

# PARAMETERS:
# ν₁ (nu1) = numerator degrees of freedom
# ν₂ (nu2) = denominator degrees of freedom

# R FUNCTIONS:
# df(x, df1, df2) - probability density function
# pf(q, df1, df2) - cumulative distribution function
# rf(n, df1, df2) - random generation

# DEMO EXAMPLE:
df1_values <- c(1, 2, 5, 10)
df2 <- 10
x_values <- seq(0, 5, length.out = 1000)

f_data <- data.frame()
for(df1 in df1_values) {
  temp_data <- data.frame(
    x = x_values,
    density = df(x_values, df1 = df1, df2 = df2),
    df1 = paste("df1 =", df1, ", df2 =", df2)
  )
  f_data <- rbind(f_data, temp_data)
}

# VISUALIZATION:
plot_f <- ggplot(f_data, aes(x = x, y = density, color = df1)) +
  geom_line(size = 1.2) +
  labs(
    title = "F-Distribution (df2 = 10)",
    subtitle = "f(x) = (Γ((ν₁+ν₂)/2) / (Γ(ν₁/2)Γ(ν₂/2))) * (ν₁/ν₂)^(ν₁/2) * x^(ν₁/2-1) * (1+(ν₁/ν₂)x)^(-(ν₁+ν₂)/2)",
    x = "Value", 
    y = "Density",
    color = "Parameters"
  ) +
  scale_color_brewer(type = "qual", palette = "Set2")

print(plot_f)

# =============================================================================
# 13. LOG-NORMAL DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Variable whose logarithm is normally distributed
# Models multiplicative processes and highly skewed data

# FORMULA:
# f(x) = (1 / (xσ√(2π))) * e^(-(ln(x)-μ)²/(2σ²))
# Mean (μ) = e^(μ + σ²/2)
# Variance (σ²) = (e^(σ²) - 1) * e^(2μ + σ²)

# PARAMETERS:
# μ (mu) = mean of underlying normal distribution
# σ (sigma) = standard deviation of underlying normal distribution

# R FUNCTIONS:
# dlnorm(x, meanlog, sdlog) - probability density function
# plnorm(q, meanlog, sdlog) - cumulative distribution function
# rlnorm(n, meanlog, sdlog) - random generation

# DEMO EXAMPLE:
mu_log <- 0
sigma_log <- 1
x_values <- seq(0.1, 5, length.out = 1000)
lognormal_data <- data.frame(
  x = x_values,
  density = dlnorm(x_values, meanlog = mu_log, sdlog = sigma_log)
)

# VISUALIZATION:
plot_lognormal <- ggplot(lognormal_data, aes(x = x, y = density)) +
  geom_line(color = "brown", size = 1.2) +
  geom_area(alpha = 0.3, fill = "wheat") +
  labs(
    title = "Log-Normal Distribution (μ = 0, σ = 1)",
    subtitle = "f(x) = (1 / (xσ√(2π))) * e^(-(ln(x)-μ)²/(2σ²))",
    x = "Value", 
    y = "Density"
  ) +
  scale_x_continuous(breaks = seq(0, 5, 0.5))

print(plot_lognormal)

# =============================================================================
# 14. WEIBULL DISTRIBUTION
# =============================================================================

# CORE IDEA:
# Flexible distribution for reliability and survival analysis
# Can model increasing, decreasing, or constant hazard rates

# FORMULA:
# f(x) = (k/λ) * (x/λ)^(k-1) * e^(-(x/λ)^k)
# Mean (μ) = λ * Γ(1 + 1/k)
# Variance (σ²) = λ² * [Γ(1 + 2/k) - (Γ(1 + 1/k))²]

# PARAMETERS:
# k = shape parameter
# λ (lambda) = scale parameter

# R FUNCTIONS:
# dweibull(x, shape, scale) - probability density function
# pweibull(q, shape, scale) - cumulative distribution function
# rweibull(n, shape, scale) - random generation

# DEMO EXAMPLE:
shape_values <- c(0.5, 1, 2, 3)
scale_param <- 1
x_values <- seq(0, 3, length.out = 1000)

weibull_data <- data.frame()
for(shape in shape_values) {
  temp_data <- data.frame(
    x = x_values,
    density = dweibull(x_values, shape = shape, scale = scale_param),
    shape = paste("k =", shape)
  )
  weibull_data <- rbind(weibull_data, temp_data)
}

# VISUALIZATION:
plot_weibull <- ggplot(weibull_data, aes(x = x, y = density, color = shape)) +
  geom_line(size = 1.2) +
  labs(
    title = "Weibull Distribution (λ = 1)",
    subtitle = "f(x) = (k/λ) * (x/λ)^(k-1) * e^(-(x/λ)^k)",
    x = "Value", 
    y = "Density",
    color = "Shape Parameter"
  ) +
  scale_color_manual(values = c("red", "blue", "green", "purple"))

print(plot_weibull)


###################################################################
##                 COMPREHENSIVE COMPARISON PLOT                 ##
###################################################################

# Create a comparison of key continuous distributions
x_range <- seq(-3, 3, length.out = 1000)
comparison_data <- data.frame(
  x = rep(x_range, 4),
  density = c(
    dnorm(x_range, 0, 1),                    # Normal
    dt(x_range, df = 3),                     # t-distribution
    dgamma(x_range + 3, shape = 2, rate = 1), # Gamma (shifted)
    dbeta((x_range + 3)/6, 2, 2) * 6         # Beta (scaled and shifted)
  ),
  distribution = rep(c("Normal", "t (df=3)", "Gamma", "Beta"), each = length(x_range))
)

plot_comparison <- ggplot(comparison_data, aes(x = x, y = density, color = distribution)) +
  geom_line(size = 1.2) +
  labs(
    title = "Comparison of Key Continuous Distributions",
    x = "Value", 
    y = "Density",
    color = "Distribution"
  ) +
  scale_color_brewer(type = "qual", palette = "Dark2") +
  theme(legend.position = "right")

print(plot_comparison)


###################################################################################
##                 SUMMARY STATISTICS AND PRACTICAL APPLICATIONS                 ##
###################################################################################

distribution_summary <- data.frame(
  Distribution = c("Bernoulli", "Binomial", "Poisson", "Geometric", "Normal", 
                   "Exponential", "Gamma", "Beta", "Uniform", "t-Distribution",
                   "Chi-Square", "F-Distribution", "Log-Normal", "Weibull"),
  Type = c("Discrete", "Discrete", "Discrete", "Discrete", "Continuous",
           "Continuous", "Continuous", "Continuous", "Continuous", "Continuous",
           "Continuous", "Continuous", "Continuous", "Continuous"),
  Key_Application = c("Binary outcomes", "Count successes", "Rare events", 
                      "Trials to success", "Natural phenomena", "Wait times",
                      "Shape flexibility", "Probabilities", "Equal likelihood",
                      "Small samples", "Goodness of fit", "ANOVA testing",
                      "Multiplicative processes", "Survival analysis"),
  R_Function = c("rbinom(n,1,p)", "rbinom(n,size,p)", "rpois(n,lambda)",
                 "rgeom(n,p)", "rnorm(n,mean,sd)", "rexp(n,rate)",
                 "rgamma(n,shape,rate)", "rbeta(n,shape1,shape2)", 
                 "runif(n,min,max)", "rt(n,df)", "rchisq(n,df)",
                 "rf(n,df1,df2)", "rlnorm(n,meanlog,sdlog)", 
                 "rweibull(n,shape,scale)")
)

print(distribution_summary)

#      Distribution       Type          Key_Application              R_Function
# 1       Bernoulli   Discrete          Binary outcomes           rbinom(n,1,p)
# 2        Binomial   Discrete          Count successes        rbinom(n,size,p)
# 3         Poisson   Discrete              Rare events         rpois(n,lambda)
# 4       Geometric   Discrete        Trials to success              rgeom(n,p)
# 5          Normal Continuous        Natural phenomena        rnorm(n,mean,sd)
# 6     Exponential Continuous               Wait times            rexp(n,rate)
# 7           Gamma Continuous        Shape flexibility    rgamma(n,shape,rate)
# 8            Beta Continuous            Probabilities  rbeta(n,shape1,shape2)
# 9         Uniform Continuous         Equal likelihood        runif(n,min,max)
# 10 t-Distribution Continuous            Small samples                rt(n,df)
# 11     Chi-Square Continuous          Goodness of fit            rchisq(n,df)
# 12 F-Distribution Continuous            ANOVA testing           rf(n,df1,df2)
# 13     Log-Normal Continuous Multiplicative processes rlnorm(n,meanlog,sdlog)
# 14        Weibull Continuous        Survival analysis rweibull(n,shape,scale)



#######################################################################
##                 KEY TAKEAWAYS FOR DATA SCIENTISTS                 ##
#######################################################################

# 1. Choose distribution based on data characteristics and domain knowledge
# 2. Normal distribution is central but not always appropriate
# 3. Use diagnostic plots to verify distributional assumptions
# 4. Consider transformations when data doesn't fit standard distributions
# 5. Understand the relationship between distributions for model selection
# 6. Use appropriate distributions for hypothesis testing and confidence intervals
