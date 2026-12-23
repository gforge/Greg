library(rms)
library(broom)
library(tidyverse)

set.seed(10)
cov <- tibble(x1 = runif(200)) |> 
  mutate(x_bool_fact = if_else(x1 > 0.5,
                               "Yes",
                               sample(c("Yes", "No"), size = n(), replace = TRUE)),
         x_multi_fact = sample(c("Strange", "Factor", "Names"), size = n(), replace = TRUE),
         ftime = rexp(n()),
         fstatus = sample(0:1, size = n(), replace = TRUE),
         x_good_predictor = fstatus * runif(n()))

ddist <- datadist(cov)
options(datadist = "ddist")

test_that("Cox model is equal to pure coxph", {
  cph_fit <- cph(Surv(ftime, fstatus) ~ x1 + x_bool_fact + x_multi_fact + x_good_predictor, data = cov)
  coxph_fit <- formula(cph_fit) |> coxph(data = cov)
  expect_equal(tidy(cph_fit) |> select(estimate, std.error) |> as.matrix(),
               tidy(coxph_fit) |> select(estimate, std.error) |> as.matrix(),
               tolerance = 1e-4)
})

test_that("Logistic model is equal to pure glm", {
  lrm_fit <- lrm(fstatus ~ x1 + x_bool_fact + x_multi_fact, data = cov)
  glm_fit <- formula(lrm_fit) |> glm(data = cov, family = binomial())
  expect_equal(tidy(lrm_fit) |> select(estimate, std.error) |> as.matrix(),
               tidy(glm_fit) |> select(estimate, std.error) |> as.matrix(),
               tolerance = 1e-4)
})

test_that("Logistic model is equal to pure glm", {
  Glm_fit <- Glm(x1 ~ x_bool_fact + x_multi_fact, data = cov)
  glm_fit <- formula(Glm_fit) |> glm(data = cov)
  expect_equal(tidy(Glm_fit) |> select(estimate, std.error) |> as.matrix(),
               tidy(glm_fit) |> select(estimate, std.error) |> as.matrix(),
               tolerance = 1e-4)
})

test_that("Ordinal orm model works with continuous and ordinal outcomes", {
  orm_cont <- orm(x1 ~ x_bool_fact + x_multi_fact, data = cov)
  res <- tidy(orm_cont)
  expect_equal(nrow(res), length(coef(orm_cont)))
  expect_false(any(is.na(res$std.error)))
  expect_equal(unname(res$std.error),
               unname(sqrt(diag(vcov(orm_cont, intercepts = "all")))))

  res_ci <- tidy(orm_cont, conf.int = TRUE)
  expect_false(any(is.na(res_ci$conf.low)))
  expect_false(any(is.na(res_ci$conf.high)))
  expect_equal(res_ci |> filter(term == "x_bool_fact=Yes") |> select(conf.low, conf.high) |> unlist() |> unname(),
               unname(confint(orm_cont)["x_bool_fact=Yes", ]))

  res_p <- tidy(orm_cont, .add_print_p_and_stat_values = TRUE)
  expect_equal(nrow(res_p), length(coef(orm_cont)))
  expect_false(any(is.na(res_p$statistic)))
  expect_false(any(is.na(res_p$p.value)))

  cov_ord <- cov |> mutate(y_ord = factor(sample(1:4, size = n(), replace = TRUE)))

  orm_ord <- orm(y_ord ~ x1 + x_bool_fact, data = cov_ord)
  lrm_ord <- lrm(y_ord ~ x1 + x_bool_fact, data = cov_ord)
  expect_equal(tidy(orm_ord) |> select(estimate, std.error) |> as.matrix(),
               tidy(lrm_ord) |> select(estimate, std.error) |> as.matrix(),
               tolerance = 1e-4)

  orm_mid <- orm_cont
  orm_mid$var <- vcov(orm_cont)
  res_mid <- tidy(orm_mid, conf.int = TRUE)
  expect_equal(nrow(res_mid), length(coef(orm_mid)))
  expect_equal(sum(!is.na(res_mid$std.error)), ncol(orm_mid$var))

  res_mid_p <- tidy(orm_mid, .add_print_p_and_stat_values = TRUE)
  expect_equal(nrow(res_mid_p), length(coef(orm_mid)))
  slope_terms <- c("x_bool_fact=Yes", "x_multi_fact=Names", "x_multi_fact=Strange")
  expect_true(all(is.na(res_mid_p |> filter(!(term %in% slope_terms)) |> pull(statistic))))
  expect_false(any(is.na(res_mid_p |> filter(term %in% slope_terms) |> pull(statistic))))
  expect_false(any(is.na(res_mid_p |> filter(term %in% slope_terms) |> pull(p.value))))

  orm_sw <- orm(x1 ~ x_bool_fact + x_multi_fact, data = cov, penalty = 1, var.penalty = "sandwich")
  res_sw <- tidy(orm_sw)
  expect_equal(nrow(res_sw), length(coef(orm_sw)))
  expect_false(any(is.na(res_sw$std.error)))
  expect_equal(unname(res_sw$std.error),
               unname(sqrt(diag(as.matrix(vcov(orm_sw, intercepts = "all"))))))

  res_sw_ci <- tidy(orm_sw, conf.int = TRUE)
  expect_false(any(is.na(res_sw_ci$conf.low)))
  expect_false(any(is.na(res_sw_ci$conf.high)))

  res_sw_p <- suppressWarnings(tidy(orm_sw, .add_print_p_and_stat_values = TRUE))
  expect_equal(nrow(res_sw_p), length(coef(orm_sw)))
  expect_false(any(is.na(res_sw_p$statistic)))
  expect_false(any(is.na(res_sw_p$p.value)))
})

test_that("tidy.rms gives Wald confidence intervals for lrm", {
  fit <- lrm(fstatus ~ x1 + x_bool_fact + x_multi_fact, data = cov)
  out <- tidy(fit, conf.int = TRUE, conf.level = 0.9)
  ci <- stats::confint.default(fit, level = 0.9)
  expect_equal(out$conf.low, ci[, 1], ignore_attr = TRUE)
  expect_equal(out$conf.high, ci[, 2], ignore_attr = TRUE)
})

test_that("tidy.rms handles cph fits with missing data", {
  cov_na <- cov
  cov_na$x1[c(2, 11)] <- NA
  fit <- cph(Surv(ftime, fstatus == 1) ~ x1 + x_bool_fact, data = cov_na)
  out <- tidy(fit, conf.int = TRUE)
  expect_equal(out$estimate, coef(fit), ignore_attr = TRUE)
  expect_false(any(is.na(out$conf.low)))
})

