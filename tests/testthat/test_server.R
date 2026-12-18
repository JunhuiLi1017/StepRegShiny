library(testthat)
library(shiny)
library(StepReg)
library(StepRegShiny)

server <- getFromNamespace("server", "StepRegShiny")
ui <- getFromNamespace("ui", "StepRegShiny")
parseGroups <- getFromNamespace("parseGroups", "StepRegShiny")

## the inputs the app always has, with their default values
default_inputs <- list(type = "linear", sle = 0.05, sls = 0.05, test_ratio = 0,
                       feature_ratio = 1, seed = 123, best_n = 3, tolerance = 1e-7,
                       weight_input = "", group_input = "", hierarchy_input = FALSE,
                       Approx_F = "Pillai", glm_test = "Rao", cox_test = "efron",
                       relative_height = 1)

run_app <- function(..., dataset = "mtcars") {
  args <- utils::modifyList(default_inputs, list(...))
  out <- NULL
  testServer(server, {
    session$setInputs(example_dataset = dataset)
    do.call(session$setInputs, args)
    session$setInputs(run_analysis = 1)
    out <<- list(model = tryCatch(stepwiseModel(), error = function(e) e),
                 printed = output$modelSelection)
  })
  out
}

final_terms <- function(model) {
  ## model[[1]] is the list of summaries per strategy and metric
  lapply(unlist(model[[1]], recursive = FALSE), function(s) rownames(coef(s))[-1])
}

test_that("parseGroups splits groups by ';' and terms by ','", {
  expect_null(parseGroups(""))
  expect_null(parseGroups("  "))
  expect_equal(parseGroups("x1, x2, x1:x2"), list(c("x1", "x2", "x1:x2")))
  expect_equal(parseGroups("a,b ; c , d;"), list(c("a", "b"), c("c", "d")))
})

test_that("each significance level slider is defined once", {
  html <- as.character(ui())
  expect_equal(lengths(regmatches(html, gregexpr('id="sle"', html))), 1)
  expect_equal(lengths(regmatches(html, gregexpr('id="sls"', html))), 1)
  for (id in c("group_input", "hierarchy_input", "best_n", "seed", "tolerance")) {
    expect_match(html, paste0('id="', id, '"'))
  }
})

test_that("interactions of continuous variables run, with and without hierarchy", {
  r <- run_app(formula_input = "mpg ~ wt * hp + qsec", strategy = c("forward", "backward"),
               metric_univariate_linear = "SL")
  expect_false(inherits(r$model, "error"))
  r <- run_app(formula_input = "mpg ~ wt * hp + qsec", strategy = c("forward", "backward"),
               metric_univariate_linear = c("SL", "AIC"), hierarchy_input = TRUE)
  expect_false(inherits(r$model, "error"))
  for (tm in final_terms(r$model)) {
    if ("wt:hp" %in% tm) expect_true(all(c("wt", "hp") %in% tm))
  }
  expect_true("hierarchy" %in% r$model[[4]]$Parameter)
})

test_that("grouped terms are passed to stepwise()", {
  r <- run_app(formula_input = "mpg ~ wt * hp + qsec", strategy = "forward",
               metric_univariate_linear = "SL", group_input = "wt, hp, wt:hp")
  expect_false(inherits(r$model, "error"))
  expect_true("grouped terms" %in% r$model[[4]]$Parameter)
  expect_equal(r$model[[4]]$Value[r$model[[4]]$Parameter == "grouped terms"], "wt+hp+wt:hp")
})

test_that("errors from stepwise() are shown in the Results tab", {
  r <- run_app(formula_input = "mpg ~ wt * hp", strategy = "forward",
               metric_univariate_linear = "SL", group_input = "wt, x99")
  expect_s3_class(r$model, "error")
  expect_match(r$printed, "Error:.*not found: x99")
})

test_that("a weight column is used and removed from '.' predictors", {
  r <- run_app(formula_input = "mpg ~ .", strategy = "forward",
               metric_univariate_linear = "AIC", weight_input = "wt")
  expect_false(inherits(r$model, "error"))
  expect_false(any(grepl("\\bwt\\b", unlist(final_terms(r$model)))))
})

test_that("glm, multivariate and subset options run", {
  r <- run_app(type = "logit", formula_input = "remiss ~ .", strategy = c("forward", "subset"),
               metric_glm_cox = c("SL", "AIC"), best_n = 1, dataset = "remission")
  expect_false(inherits(r$model, "error"))
  r <- run_app(formula_input = "cbind(mpg, drat) ~ . + 0", strategy = "bidirection",
               metric_multivariate_linear = c("SL", "SBC"))
  expect_false(inherits(r$model, "error"))
  r <- run_app(type = "cox", formula_input = "Surv(time, status) ~ .", strategy = "backward",
               metric_glm_cox = "SL", dataset = "lung")
  expect_false(inherits(r$model, "error"))
})

test_that("model performance needs a test set; the report renders with and without it", {
  render_report <- function(...) {
    args <- utils::modifyList(default_inputs, list(...))
    path <- NULL
    testServer(server, {
      session$setInputs(example_dataset = "mtcars")
      do.call(session$setInputs, args)
      session$setInputs(run_analysis = 1)
      f <- output$download
      path <<- c(exists = file.exists(f), size = if (file.exists(f)) file.size(f) else 0)
    })
    path
  }
  r <- run_app(formula_input = "mpg ~ wt * hp + qsec", strategy = "forward",
               metric_univariate_linear = "AIC")
  expect_null(r$model[[3]])
  r <- run_app(formula_input = "mpg ~ wt * hp + qsec", strategy = "forward",
               metric_univariate_linear = "AIC", test_ratio = 0.25)
  expect_s3_class(r$model[[3]], "data.frame")
  skip_if_not(rmarkdown::pandoc_available())
  for (tr in c(0, 0.25)) {
    f <- render_report(formula_input = "mpg ~ wt * hp + qsec", strategy = "forward",
                       metric_univariate_linear = "AIC", test_ratio = tr)
    expect_true(as.logical(f[["exists"]]))
    expect_gt(f[["size"]], 1000)
  }
})
