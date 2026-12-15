# Extracted from test-fit.R:1460

# test -------------------------------------------------------------------------
set.seed(7)
data <- expand.grid(age = c("0-4", "5-9", "10-14"),
                      sex = c("F", "M"),
                      time = 2001:2006,
                      stringsAsFactors = FALSE)
data$x <- rnorm(nrow(data))
data$size <- 100
data$succ <- rbinom(nrow(data), data$size, plogis(-1 + 0.3 * data$x))
mod <- mod_binom(succ ~ age * sex + time, data = data, size = size)
mod <- set_covariates(mod, ~ x)
mod <- set_n_draw(mod, n_draw = 10)
expect_no_error(ans <- fit(mod, method = "inner-outer", quiet = TRUE))
expect_true(is_fitted(ans))
