test_that("batch plans preserve simulation results across runs and workers", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  mod <- house()
  scenarios <- list(low = ev(amt = 100), high = ev(amt = 200))
  plan <- mrgsim_plan(mod, end = 4, data = scenarios, workers = 2)
  on.exit(close(plan))
  single <- mrgsim_plan(mod, end = 4, workers = 1)
  on.exit(close(single), add = TRUE)

  out <- mrgsim_batch(plan, seed = 10)
  expect_identical(names(out), names(scenarios))
  expect_s4_class(out[[1]], "mrgsims")
  expect_equal(out, mrgsim_batch(plan, seed = 10))
  expect_equal(out, mrgsim_batch(single, scenarios, seed = 10))
  expect_false(identical(out, mrgsim_batch(plan, seed = 11)))

  expect_identical(mrgsim_batch(plan, list()), list())
  expect_error(mrgsim_batch(plan, data.frame(ID = 1)), "list of data")
  expect_error(mrgsim_batch(plan, list(data.frame(time = 0))), "ID column")
  expect_equal(out, mrgsim_batch(plan, seed = 10))
  close(plan)
  expect_error(mrgsim_batch(plan), "open simulation plan")
})

test_that("batch summaries agree with serial simulations", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  mod <- zero_re(house())
  scenarios <- list(low = ev(amt = 100), high = ev(amt = 200))
  peak <- function(out) max(as.data.frame(out)$CP)
  plan <- mrgsim_plan(mod, end = 4, workers = 1, summary = peak)
  on.exit(close(plan))
  serial <- lapply(scenarios, function(data) peak(mrgsim(mod, data, end = 4)))
  expect_equal(mrgsim_batch(plan, scenarios), serial)
})

test_that("one-off batch from a model object matches a plan", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  mod <- house()
  scenarios <- list(low = ev(amt = 100), high = ev(amt = 200))
  plan <- mrgsim_plan(mod, end = 4, workers = 1)
  on.exit(close(plan))
  expect_equal(
    mrgsim_batch(mod, scenarios, seed = 10, end = 4, workers = 1),
    mrgsim_batch(plan, scenarios, seed = 10)
  )
  peak <- function(out) max(as.data.frame(out)$CP)
  expect_type(mrgsim_batch(mod, scenarios, end = 4, workers = 1, summary = peak),
              "list")
  expect_error(mrgsim_batch(mod), "list of data")
  expect_error(mrgsim_batch(plan, scenarios, workers = 3), "only when")
  expect_error(mrgsim_batch(plan, scenarios, end = 8), "only when")
})

test_that("a plan stops its workers when garbage collected", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  plan <- mrgsim_plan(house(), workers = 1)
  pool <- plan$handle$pool
  rm(plan)
  invisible(gc())
  expect_error(mizu::mizu_map(pool, list(1), identity))
})

test_that("replicates of one data set record the replicate number", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  mod <- omat(house(end = 4), dmat(0.1, 0.1, 0.1, 0.1))
  e <- ev(amt = 100)
  out <- mrgsim_replicate(mod, e, n = 4, seed = 1, workers = 2)
  expect_length(out, 4)
  expect_s4_class(out[[1]], "mrgsims")
  expect_identical(
    lapply(out, function(x) unique(as.data.frame(x)$rep)),
    lapply(1:4, function(i) i)
  )
  # random effects differ between replicates but are reproducible by seed
  expect_false(identical(as.data.frame(out[[1]])$CP, as.data.frame(out[[2]])$CP))
  expect_equal(out, mrgsim_replicate(mod, e, n = 4, seed = 1, workers = 1))

  plan <- mrgsim_plan(mod, workers = 1, summary = function(x) max(as.data.frame(x)$r2))
  on.exit(close(plan))
  expect_equal(unlist(mrgsim_replicate(plan, e, n = 3, name = "r2")), 1:3)
  expect_error(mrgsim_replicate(plan, e, n = 0), "positive integer")
  expect_error(mrgsim_replicate(plan, list(e), n = 1), "data frame, matrix")
  expect_error(mrgsim_replicate(plan, e, n = 1, workers = 2), "only when")
})

test_that("a shared pool runs different models and outlives plans", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  pool <- mrgsim_pool(2)
  on.exit(close(pool))
  e <- ev(amt = 100)
  a <- house(end = 4)
  b <- house(end = 8)
  expect_equal(
    mrgsim_batch(a, list(x = e), pool = pool),
    mrgsim_batch(a, list(x = e), workers = 1)
  )
  expect_equal(max(mrgsim_batch(b, list(e), pool = pool)[[1]]$time), 8)
  expect_equal(max(mrgsim_batch(a, list(e), pool = pool, end = 12)[[1]]$time), 12)
  expect_length(mrgsim_replicate(a, e, n = 3, pool = pool), 3)

  plan <- mrgsim_plan(a, pool = pool, data = list(e))
  expect_length(mrgsim_batch(plan), 1)
  close(plan)
  expect_error(mrgsim_batch(plan), "open simulation plan")
  expect_length(mrgsim_batch(b, list(e), pool = pool), 1)   # pool still running

  expect_error(mrgsim_batch(a, list(e), pool = pool, workers = 2), "not both")
  expect_error(mrgsim_plan(a, pool = pool, workers = 2), "not both")
  expect_error(mrgsim_batch(a, list(e), pool = list()), "open pool")
  plan <- mrgsim_plan(a, workers = 1)
  on.exit(close(plan), add = TRUE)
  expect_error(mrgsim_batch(plan, list(e), pool = pool), "only when")

  close(pool)
  expect_error(mrgsim_batch(a, list(e), pool = pool), "open pool")
})

test_that("a plan is a common setup that accepts different models and data", {
  skip_if_not_installed("mizu", minimum_version = "0.1.1")
  a <- house(end = 4)
  b <- house(end = 8)
  e <- ev(amt = 100)
  peak <- function(out) max(as.data.frame(out)$time)

  plan <- mrgsim_plan(workers = 1, summary = peak)       # no model
  on.exit(close(plan))
  expect_equal(mrgsim_batch(plan, list(e), model = a), list(4))
  expect_equal(mrgsim_batch(plan, list(e, e), model = b), list(8, 8))
  expect_equal(unlist(mrgsim_replicate(plan, e, n = 2, model = b)), c(8, 8))
  expect_error(mrgsim_batch(plan, list(e)), "no model")
  expect_error(mrgsim_batch(plan, model = a), "list of data")
  expect_error(mrgsim_plan(data = list(e)), "needs a model")
  expect_error(mrgsim_batch(a, list(e), model = b), "only when")

  # staged data: plan's model by default, another model re-ships the data
  staged <- mrgsim_plan(a, data = list(x = e), workers = 1, summary = peak)
  on.exit(close(staged), add = TRUE)
  expect_equal(mrgsim_batch(staged), list(x = 4))
  expect_equal(mrgsim_batch(staged, model = b), list(x = 8))
  expect_equal(mrgsim_batch(staged), list(x = 4))
})
