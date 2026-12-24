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
  expect_warning(res_mid <- tidy(orm_mid, conf.int = TRUE), "middle intercept")
  expect_equal(nrow(res_mid), length(coef(orm_mid)))
  expect_equal(sum(!is.na(res_mid$std.error)), ncol(orm_mid$var))

  expect_warning(res_mid_p <- tidy(orm_mid, .add_print_p_and_stat_values = TRUE),
                 "middle intercept")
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

test_that("orm errors from vcov() are not hidden", {
  fit <- orm(x1 ~ x_bool_fact, data = cov)
  class(fit) <- c("brokenVcov", class(fit))
  .S3method("vcov", "brokenVcov", function(object, ..., intercepts = "mid") {
    if (identical(intercepts, "all")) stop("singular information matrix")
    NextMethod(intercepts = intercepts)
  })
  expect_error(tidy(fit), "singular information matrix")
})

test_that("Coefficients without a variance are an error", {
  ols_fit <- ols(x1 ~ x_multi_fact, data = cov)
  colnames(ols_fit$var)[2] <- rownames(ols_fit$var)[2] <- "renamed"
  expect_error(tidy(ols_fit), "x_multi_fact=Names")

  orm_mid <- orm(x1 ~ x_multi_fact, data = cov)
  orm_mid$var <- vcov(orm_mid)
  colnames(orm_mid$var)[2] <- rownames(orm_mid$var)[2] <- "renamed"
  expect_error(suppressWarnings(tidy(orm_mid)), "x_multi_fact=Names")
})

test_that("A Matrix vcov works for models other than orm", {
  lrm_fit <- lrm(fstatus ~ x1 + x_bool_fact, data = cov)
  expected <- tidy(lrm_fit)
  lrm_fit$var <- Matrix::Matrix(vcov(lrm_fit), sparse = FALSE)
  expect_equal(tidy(lrm_fit), expected)
})

test_that("orm intercepts have no column_term", {
  # The outcome is called y, the same as the start of the intercept names
  cov_y <- cov |> mutate(y = x1,
                         y_ord = factor(sample(1:4, size = n(), replace = TRUE)))
  fits <- list(orm(y ~ x_multi_fact, data = cov_y),
               orm(y_ord ~ x_multi_fact, data = cov_y))
  for (fit in fits) {
    is_intercept <- seq_along(coef(fit)) <= fit$non.slopes
    for (add_p in c(FALSE, TRUE)) {
      res <- tidy(fit, .add_print_p_and_stat_values = add_p)
      expect_true(all(is.na(res$column_term[is_intercept])))
      expect_true(all(is.na(res$factor[is_intercept])))
      expect_equal(unique(res$column_term[!is_intercept]), "x_multi_fact")
      expect_equal(anyNA(res$p.value), !add_p)
    }
  }
})

test_that("Standard errors match vcov() across rms models", {
  cov_ord <- cov |> mutate(y_ord = factor(sample(1:4, size = n(), replace = TRUE)))
  fits <- list(
    lrm(fstatus ~ x1 + x_multi_fact, data = cov),
    lrm(y_ord ~ x1 + x_multi_fact, data = cov_ord),
    lrm(fstatus ~ x1 + x_multi_fact, data = cov, penalty = 1),
    ols(x1 ~ x_multi_fact, data = cov),
    ols(x1 ~ x_multi_fact, data = cov, penalty = 1, var.penalty = "sandwich"),
    cph(Surv(ftime, fstatus) ~ x1 + x_multi_fact, data = cov),
    cph(Surv(ftime, fstatus) ~ x1 + x_multi_fact, data = cov, penalty = 1),
    orm(fstatus ~ x1 + x_multi_fact, data = cov),
    orm(y_ord ~ x1 + x_multi_fact, data = cov_ord),
    orm(x1 ~ x_multi_fact, data = cov),
    orm(y_ord ~ x1 + x_multi_fact, data = cov_ord, penalty = 1, var.penalty = "sandwich")
  )
  for (fit in fits) {
    res <- tidy(fit)
    expect_equal(res$term, names(coef(fit)))
    v <- if (inherits(fit, "orm")) vcov(fit, intercepts = "all") else vcov(fit)
    expect_equal(unname(res$std.error), unname(sqrt(diag(as.matrix(v)))))
  }
})

test_that("Forest plot data leaves out multiple orm intercepts", {
  fit <- orm(x1 ~ x_multi_fact, data = cov)
  slopes <- names(coef(fit))[-seq_len(fit$non.slopes)]
  data <- Greg:::getModelData4Forestplot(list(Ordinal = fit))
  expect_equal(data$term[!data$is.summary], slopes)

  # The single intercept of a binary outcome stays, as for other models
  binary_fit <- orm(fstatus ~ x_multi_fact, data = cov)
  data <- Greg:::getModelData4Forestplot(list(Binary = binary_fit))
  expect_equal(data$term[!data$is.summary], names(coef(binary_fit)))
})
