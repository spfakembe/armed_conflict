# Performing simulations

install.packages("foreach")
install.packages("parallel")
install.packages("tictoc")

library(foreach)
library(parallel)
library(tictoc)
library(gt)


############ ESTIMATING BIAS ##########################

##### Simulating each variable (one-time example) ##############

## set simulation parameters
n <- 100     # sample size
pz <- 0.2    # probability of Z = 1
alpha0 <- 0  # logit probability of x = 1 in non-smokers (z = 0)    
alpha1 <- 1  # log odds ratio of x = 1 in smokers (z = 1) vs non-smokers
beta0 <- -3  # logit prob of y = 1 in non-coffee drinkers (x = 0) and non-smokers (z = 0)
beta1 <- 0       
beta2 <- 2

## generate confounder Z from a binomial distribution
z <- rbinom(n, size = 1, prob = pz)
## compute probability of observing X = 1 from the inverse logit function
px <- exp(alpha0 + alpha1 * z) / (1 + exp(alpha0 + alpha1 * z))
## randomly generate binary variable X from the above probability
x <- rbinom(n, size = 1, prob = px)
## randomly generate binary variable Y from the inverse logistic function
py <- exp(beta0 + beta1 * x + beta2 * z) / (1 + exp(beta0 + beta1 * x + beta2 * z))
y <- rbinom(n, size = 1, prob = py)

## combine three random variables into a data frame
dat <- data.frame(lung = y, coffee = x, smoke = z)

## fit unadjusted logistic regression model
unadj.mod <- glm(lung ~ coffee, data = dat, family = "binomial")
unadj.coef <- summary(unadj.mod)$coef
unadj.coef
unadj.bias <- unadj.coef[2] - beta1
unadj.bias

## fit adjusted logistic regression model
adj.mod <- glm(lung ~ coffee + smoke, data = dat, family = "binomial")
adj.coef <- summary(adj.mod)$coef
adj.coef
adj.bias <- adj.coef[2] - beta1
adj.bias


##### Repeating the process many times #########

# set parameters
n <- 100
b0 <- 1; b1 <- 2
# repeat simulation 5 times
simout <- foreach(i=1:5, .combine=rbind) %do% {
  set.seed(i + 2024)  # set seed for reproducibility
  x <- rnorm(n)
  y <- b0 + b1*x + rnorm(n)
  bias <- coef(lm(y ~ x))[2] - b1 # calculate bias for each simulation
}
simout
mean.bias <- mean(simout)

## Include a bias funciton
## set parameters
n <- 100; b0 <- 1; b1 <- 2

## Define the bias function
bias_f <- function(i){
  set.seed(i + 2024)  # set seed for reproducibility
  x <- rnorm(n)
  y <- b0 + b1 * x + rnorm(n)
  bias <- coef(lm(y ~ x))[2] - b1
  return(bias)
}

tictoc::tic() # Start timing

sim_out <- mclapply(
  1:5,         # Input for bias_f
  bias_f,      # Function to repeat
  mc.cores = 5 # Number of cores to use
) %>% unlist() # Simplify result structure

tictoc::toc()  # End timing

################ END BIAS ESTIMATION ############################



####### ESTIMATING TYPE 1 ERROR RATE FOR ADJUSTED AND UNADJUSTED MODELS ################

# set parameters
n <- 500
nsim <- 1000
sig_level <- 0.05
pz <- 0.2
alpha0 <- 0
alpha1_values <- c(0,1,2)
beta0 <- -3
beta1 <- 0
beta2 <- 2

## Define the type 1 function
type1_f <- function(i, alpha1){
  set.seed(i + 2024 + 1000*alpha1)  # set seed for reproducibility

  z <- rbinom(n, size = 1, prob = pz)
  px <- exp(alpha0 + alpha1 * z) / (1 + exp(alpha0 + alpha1 * z))
  x <- rbinom(n, size = 1, prob = px)
  py <- exp(beta0 + beta1 * x + beta2 * z) / (1 + exp(beta0 + beta1 * x + beta2 * z))
  y <- rbinom(n, size = 1, prob = py)
  
  dat <- data.frame(lung = y, coffee = x, smoke = z)

  # Fit unadjusted model
  unadj.mod <- glm(lung ~ coffee, data = dat, family = "binomial")

  # Fit adjuated model
  adj.mod <- glm(lung ~ coffee + smoke, data = dat, family = "binomial")

  # Extract p-values for coffee
  p_unadj <- summary(unadj.mod)$coef["coffee", "Pr(>|z|)"]
  p_adj <- summary(adj.mod)$coef["coffee", "Pr(>|z|)"]

  # Create a data set of rejection decisions
  data.frame(alpha1 = alpha1,
    simulation = i,
    unadj_reject = p_unadj < sig_level,
    adj_reject = p_adj < sig_level
  )
}

# Simulation for each alpha1
tictoc::tic() # Start timing

sim_out <- foreach(
  a1 = alpha1_values,
  .combine = rbind
) %:% 
  foreach(
    i = 1:nsim,
    .combine = rbind
  ) %do% {type1_f(i, a1)}

tictoc::toc()  # End timing

### Calculating type 1 error rates ###
type1_results <- aggregate(
  cbind(unadj_reject, adj_reject) ~ alpha1,
  data = sim_out,
  FUN = mean,
  na.rm = TRUE
)

names(type1_results) <- c(
  "alpha",
  "unadjusted_type1_error",
  "adjusted_type1_error"
)

type1_results

## Save table as pdf
type1_table <- type1_results |>
  dplyr::select(
    alpha,
    unadjusted_type1_error,
    adjusted_type1_error
  ) |>
  gt() |>
  tab_header(
    title = md("**Type I error rate**")
  ) |>
  cols_label(
    alpha = html("&alpha;<sub>1</sub>"),
    unadjusted_type1_error = "Unadjusted",
    adjusted_type1_error = "Adjusted"
  ) |>
  fmt_number(
    columns = c(
      unadjusted_type1_error,
      adjusted_type1_error
    ),
    decimals = 3
  ) |>
  cols_align(
    align = "center",
    columns = everything()
  ) |>
  tab_options(
    heading.align = "center",
    heading.title.font.size = px(22),
    column_labels.font.size = px(18),
    table.font.size = px(16),
    data_row.padding = px(12),
    table.border.top.style = "none",
    table.border.bottom.style = "solid",
    table.border.bottom.width = px(1),
    column_labels.border.top.style = "solid",
    column_labels.border.bottom.style = "solid",
    row.striping.include_table_body = FALSE
  )

type1_table

gtsave(
  type1_table,
  filename = "./Report/type1_error_table.pdf"
)

