# Extracted from test-fit.R:1491

# test -------------------------------------------------------------------------
data <- expand.grid(age = c("0-4", "5-9", "10+"), time = 2011:2016)
data$y <- 5
mod <- mod_norm(y ~ age + time, data = data)
expect_error(fit(mod),
               "Can't find the maximum of the log posterior.")
expect_error(fit(mod, optimizer = "BFGS"),
               "Can't find the maximum of the log posterior.")
