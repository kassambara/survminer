context("ggadjustedcurves")

# Regression test for #501 / #628: ggadjustedcurves() / surv_adjustedcurves()
# errored with "cannot xtfrm data frame" for a tibble input, because the curve
# helpers index columns with data[, variable], which returns a one-column
# tibble (not a vector) that then fails in sort()/unique(). The data is now
# coerced to a plain data.frame, so tibble and data.frame give identical curves.
test_that("ggadjustedcurves() accepts a tibble input (#501, #628)", {
  library(survival)
  df <- lung
  df$sex <- factor(df$sex)
  fit <- coxph(Surv(time, status) ~ sex + age, data = df)
  tb <- tibble::as_tibble(df)

  # default method ("conditional"): tibble must not error and must match df
  expect_error(ggadjustedcurves(fit, data = tb, variable = "sex"), NA)

  # tibble and data.frame produce identical adjusted curves for each method
  for (m in c("single", "average", "conditional")) {
    v <- if (m == "single") NULL else "sex"
    r_df <- surv_adjustedcurves(fit, data = df, variable = v, method = m)
    r_tb <- surv_adjustedcurves(fit, data = tb, variable = v, method = m)
    expect_equal(r_tb, r_df)
  }
})

# The "marginal" method also indexes the `reference` argument, so a tibble
# passed there (not just as `data`) must be coerced too (#628 review).
test_that("marginal adjusted curves accept tibble data and reference (#628)", {
  library(survival)
  fit2 <- coxph(Surv(stop, event) ~ size + strata(rx), data = bladder)
  df <- bladder
  tb <- tibble::as_tibble(df)

  base <- surv_adjustedcurves(fit2, data = df, variable = "rx",
                              method = "marginal", reference = df)
  # tibble as data, as reference, and as both -> identical to the data.frame run
  expect_equal(surv_adjustedcurves(fit2, data = tb, variable = "rx",
                                   method = "marginal", reference = df), base)
  expect_equal(surv_adjustedcurves(fit2, data = df, variable = "rx",
                                   method = "marginal", reference = tb), base)
  expect_equal(surv_adjustedcurves(fit2, data = tb, variable = "rx",
                                   method = "marginal", reference = tb), base)
})

# method = "marginal" reweights each group to the covariate distribution of the
# reference. With one binary confounder the weights have a closed form.
.marginal_data <- function() {
  # z = 1 has the higher hazard and is common in group "b"; within a level of z
  # both groups have exactly the same event times, so the group has no effect.
  z0 <- c(4, 8, 12, 16); z1 <- c(1, 2, 3, 4)
  rbind(
    data.frame(g = "a", z = 0, time = rep(z0, 8)),
    data.frame(g = "a", z = 1, time = rep(z1, 2)),
    data.frame(g = "b", z = 0, time = rep(z0, 2)),
    data.frame(g = "b", z = 1, time = rep(z1, 8))
  )
}

.group_gap <- function(curve) {
  s <- split(curve$surv, curve$variable)
  max(abs(s[["a"]] - s[["b"]]))
}

test_that("marginal curves coincide when groups differ only by a confounder", {
  df <- .marginal_data()
  df$status <- 1
  fit <- survival::coxph(survival::Surv(time, status) ~ z + strata(g), data = df)
  cv <- surv_adjustedcurves(fit, data = df, variable = "g", method = "marginal")
  expect_lt(.group_gap(cv), 1e-6)

  # also when balancing to a reference other than the full data
  cv_a <- surv_adjustedcurves(fit, data = df, variable = "g", method = "marginal",
                              reference = df[df$g == "a", ])
  expect_lt(.group_gap(cv_a), 1e-6)
  # the high hazard is less common in that reference
  expect_gt(max(cv_a$surv - cv$surv), 0.05)
})

test_that("marginal curves do not depend on the position of strata()", {
  df <- .marginal_data()
  df$status <- 1
  df$x <- rep(c(0, 0, 1), length.out = nrow(df))
  curve_for <- function(f) {
    fit <- survival::coxph(f, data = df)
    surv_adjustedcurves(fit, data = df, variable = "g", method = "marginal")
  }
  last   <- curve_for(survival::Surv(time, status) ~ x + z + strata(g))
  middle <- curve_for(survival::Surv(time, status) ~ x + strata(g) + z)
  first  <- curve_for(survival::Surv(time, status) ~ strata(g) + x + z)
  expect_equal(middle, last)
  expect_equal(first, last)
})

test_that("marginal curves are balanced on a continuous confounder", {
  set.seed(1)
  n <- 600
  z <- rnorm(n)
  df <- data.frame(z, g = ifelse(runif(n) < plogis(1.5 * z), "b", "a"), status = 1)
  # the hazard depends on z only
  df$time <- pmin(ceiling(rexp(n, 0.1 * exp(z))), 20)
  fit <- survival::coxph(survival::Surv(time, status) ~ z + strata(g), data = df)
  p <- fitted(glm(g == "b" ~ z, binomial, df))
  df$w <- ifelse(df$g == "b", 1/p, 1/(1 - p))
  hand <- survival::survexp(~ g, data = df, ratetable =
    survival::coxph(survival::Surv(time, status) ~ g, data = df, weights = w))
  cv <- surv_adjustedcurves(fit, data = df, variable = "g", method = "marginal")
  expect_equal(cv$surv[cv$variable == "b" & cv$time > 0], unname(hand$surv[, 2]),
               tolerance = 1e-6)
  expect_lt(.group_gap(cv), 0.07)
})

test_that("marginal curves balance on other strata and on interactions with the group", {
  df <- .marginal_data()
  df$status <- 1
  df$h <- rep(c(0, 1, 1), length.out = nrow(df))
  curve_for <- function(f, variable = "g") {
    fit <- survival::coxph(f, data = df)
    surv_adjustedcurves(fit, data = df, variable = variable, method = "marginal")
  }
  both <- curve_for(survival::Surv(time, status) ~ z + h + strata(g))
  expect_equal(curve_for(survival::Surv(time, status) ~ strata(h) + z + strata(g)), both)
  expect_equal(curve_for(survival::Surv(time, status) ~ g + g:z + h), both)
  # terms that depend on all the rows
  expect_equal(curve_for(survival::Surv(time, status) ~ I(z - mean(z)) + h + strata(g)), both)
  expect_equal(curve_for(survival::Surv(time, status) ~ cut(z, 2) + h + strata(g)), both)
  # a 0/1 grouping variable gives the same curves
  df$g01 <- as.numeric(df$g == "b")
  expect_equal(curve_for(survival::Surv(time, status) ~ z + h + g01, "g01")$surv, both$surv)
})

test_that("marginal curves do not depend on the group labels", {
  df <- .marginal_data()
  df$status <- 1
  fit <- survival::coxph(survival::Surv(time, status) ~ z + strata(g), data = df)
  low <- surv_adjustedcurves(fit, data = df, variable = "g", method = "marginal")
  # "A"/"B" sort before "_reference_" in the C locale, "a"/"b" after it
  df$g <- toupper(df$g)
  fit <- survival::coxph(survival::Surv(time, status) ~ z + strata(g), data = df)
  up <- surv_adjustedcurves(fit, data = df, variable = "g", method = "marginal")
  expect_equal(up$surv, low$surv)
})
