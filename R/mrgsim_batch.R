#' Simulate a batch of independent data sets
#'
#' A plan keeps local R worker processes alive across batches. Each element
#' of the batch is passed as `data` to [mrgsim()] in a worker, with the
#' model and simulation arguments from the plan.
#'
#' @param x A compiled mrgsolve model object, or `NULL` for a plan that takes
#'   the model when a batch is run (see `model`). The shared object must remain
#'   accessible to the workers for the lifetime of the plan.
#' @param ... Fixed arguments passed to [mrgsim()] for every simulation.
#' @param workers Positive integer number of R worker processes.
#' @param data A list of data frames, matrices, or event objects. Supply
#'   `data` when creating the plan to stage it for repeated batches.
#'   Supplying `data` to `mrgsim_batch()` runs a one-off batch.
#' @param summary Optional function called on each simulation result in the
#'   worker. Its return value is sent back in place of the simulation result.
#'   Use qualified package names and capture any needed local variables.
#' @param model A model object to use for this batch in place of the plan's
#'   model. The plan's pool, fixed arguments and summary are reused.
#' @param plan A plan returned by `mrgsim_plan()`. For a one-off batch, a
#'   compiled model object may be supplied instead; see details.
#' @param seed Optional integer seed. The random stream for each list
#'   position is independent of worker count and scheduling.
#' @param pool A pool from [mrgsim_pool()]. In `mrgsim_plan()`, the plan uses
#'   these workers (and leaves them running when closed) instead of starting
#'   its own. In `mrgsim_batch()`, supply it with a model object to run on
#'   existing workers.
#' @param workers,summary,... For a one-off batch (`plan` is a model object),
#'   the number of workers, the summary function, and fixed arguments passed
#'   to [mrgsim()]. See `mrgsim_plan()`.
#' @return `mrgsim_plan()` returns a plan. `mrgsim_batch()` returns a list
#'   of results in input order with the input names.
#' @details
#' This experimental interface requires the optional mizu package. Use
#' `close(plan)` to stop the workers when finished; workers are also stopped
#' when the plan is garbage collected or the R session ends normally.
#' Workers can be orphaned if the R process is killed. Passing a model object
#' to `mrgsim_batch()` starts a pool, runs the batch, and stops the pool in
#' one call; use a plan when running more than one batch. A plan is a common
#' setup (workers, fixed arguments, summary) that can be reused with different
#' data and, via `model`, different models. The workers retain
#' loaded model code between jobs. Model code must initialize mutable state
#' as needed for each simulation. Errors in individual jobs fail the batch.
#' @md
#' @export
mrgsim_plan <- function(x = NULL, ..., workers = 2L, data = NULL, summary = NULL,
                        pool = NULL) {
  if(!is.null(x) && !is.mrgmod(x)) mod_first()
  if(!is.null(summary) && !is.function(summary)) {
    stop("`summary` must be a function or NULL.", call. = FALSE)
  }
  if(!is.null(data)) {
    validate_batch_data(data)
    if(is.null(x)) {
      stop("Staged `data` needs a model; supply `x` or pass `data` to ",
           "`mrgsim_batch()`.", call. = FALSE)
    }
  }
  if(is.null(pool)) {
    handle <- mrgsim_pool(workers)
    owns <- TRUE
  } else {
    if(!missing(workers)) stop("Supply `pool` or `workers`, not both.", call. = FALSE)
    check_pool(pool)
    handle <- pool
    owns <- FALSE
  }
  if(!is.null(x)) x <- locate_model(x)
  args <- list(...)
  plan <- new.env(parent = emptyenv())
  # The plan holds the pool object, which keeps a shared pool alive and, for
  # a plan that owns its pool, stops the workers when the plan is collected.
  plan$handle <- handle
  plan$owns <- owns
  ready <- FALSE
  on.exit(if(!ready && owns) close(handle))
  plan$model <- x
  plan$args <- args
  plan$summary <- summary
  if(!is.null(data)) {
    plan$prepared <- mizu::mizu_map_prepare(
      handle$pool, data, simulate_batch_item, model = x, args = args,
      summarize = summary
    )
    plan$data <- data
    plan$data_names <- names(data)
  }
  class(plan) <- "mrgsim_plan"
  ready <- TRUE
  plan
}

#' Create a pool of simulation workers
#'
#' A pool is a set of local R worker processes that is independent of any
#' model. Pass it to [mrgsim_plan()], [mrgsim_batch()], or
#' [mrgsim_replicate()] with `pool =` to run different models on the same
#' workers without restarting them.
#'
#' @param workers Positive integer number of R worker processes.
#' @return A pool object. Use `close(pool)` to stop the workers; they are also
#'   stopped when the pool is garbage collected or the R session ends
#'   normally.
#' @examples
#' \dontrun{
#' pool <- mrgsim_pool(4)
#' a <- mrgsim_batch(mod1, batches, pool = pool, end = 24)
#' b <- mrgsim_batch(mod2, batches, pool = pool, end = 48)
#' close(pool)
#' }
#' @seealso [mrgsim_plan()]
#' @md
#' @export
mrgsim_pool <- function(workers = 2L) {
  if(!is.numeric(workers) || length(workers) != 1L ||
     !is.finite(workers) || workers < 1 || workers > .Machine$integer.max ||
     workers != floor(workers)) {
    stop("`workers` must be a positive integer.", call. = FALSE)
  }
  if(!requireNamespace("mizu", quietly = TRUE) ||
     utils::packageVersion("mizu") < "0.1.1") {
    stop('Install mizu (>= 0.1.1) to create a simulation pool.', call. = FALSE)
  }
  pool <- new.env(parent = emptyenv())
  pool$pool <- mizu::mizu_pool(n_workers = as.integer(workers))
  class(pool) <- "mrgsim_pool"
  # The finalizer must not reference `pool`; it receives the environment.
  reg.finalizer(pool, stop_plan_pool, onexit = TRUE)
  pool
}

#' @export
close.mrgsim_pool <- function(con, ...) {
  stop_plan_pool(con)
  con$pool <- NULL
  invisible(NULL)
}

check_pool <- function(pool) {
  if(!inherits(pool, "mrgsim_pool") || is.null(pool$pool)) {
    stop("`pool` must be an open pool from `mrgsim_pool()`.", call. = FALSE)
  }
}

# Workers find a model's shared object through its soloc.
locate_model <- function(x) {
  if(!is.mrgmod(x)) mod_first()
  if(!inherits(x, "packmod")) {
    x@soloc <- dirname(normalizePath(as.list(x)[["sodll"]], mustWork = TRUE))
  }
  x
}

# Model for this batch: an explicit `model`, else the plan's.
batch_model <- function(plan, model) {
  if(!is.null(model)) return(locate_model(model))
  if(is.null(plan$model)) {
    stop("This plan has no model; supply `model`.", call. = FALSE)
  }
  plan$model
}

check_no_model <- function(plan, model) {
  if(is.mrgmod(plan) && !is.null(model)) {
    stop("`model` applies only when `plan` is a plan; ",
         "supply the model as `plan` instead.", call. = FALSE)
  }
}

# A model object starts a plan (the caller closes it; a supplied `pool` is
# shared and left running); an existing plan is used as is and may not be
# combined with plan-creation arguments.
resolve_plan <- function(plan, data, extra, workers_given, ..., workers, summary,
                         pool) {
  if(is.mrgmod(plan)) {
    if(is.null(data)) stop("Supply a list of data sets to simulate.", call. = FALSE)
    if(is.null(pool)) {
      return(mrgsim_plan(plan, ..., workers = workers, summary = summary))
    }
    if(workers_given) stop("Supply `pool` or `workers`, not both.", call. = FALSE)
    return(mrgsim_plan(plan, ..., summary = summary, pool = pool))
  }
  if(extra) {
    stop("`workers`, `summary`, `pool` and simulation arguments apply only ",
         "when `plan` is a model object; set them in `mrgsim_plan()`.",
         call. = FALSE)
  }
  plan
}

stop_plan_pool <- function(e) {
  if(!is.null(e$pool)) try(mizu::mizu_pool_stop(e$pool), silent = TRUE)
  invisible(NULL)
}

#' @rdname mrgsim_plan
#' @export
mrgsim_batch <- function(plan, data = NULL, seed = NULL, ..., model = NULL,
                         workers = 2L, summary = NULL, pool = NULL) {
  check_no_model(plan, model)
  owned <- is.mrgmod(plan)
  plan <- resolve_plan(
    plan, data,
    ...length() > 0L || !missing(workers) || !missing(summary) || !missing(pool),
    !missing(workers), ..., workers = workers, summary = summary, pool = pool
  )
  if(owned) on.exit(close(plan), add = TRUE)
  if(!inherits(plan, "mrgsim_plan") || is.null(plan$handle$pool)) {
    stop("`plan` must be an open simulation plan.", call. = FALSE)
  }
  if(is.null(data) && is.null(plan$data)) {
    stop("Supply a list of data sets to simulate.", call. = FALSE)
  }
  if(is.null(data) && is.null(model)) {
    result_names <- plan$data_names
    task <- mizu::mizu_map_run(plan$prepared, .seed = seed)
  } else {
    # Staged data was prepared for the plan's model; a different model ships it.
    if(is.null(data)) data <- plan$data else validate_batch_data(data)
    result_names <- names(data)
    task <- mizu::mizu_map(
      plan$handle$pool, data, simulate_batch_item,
      model = batch_model(plan, model), args = plan$args,
      summarize = plan$summary, .seed = seed
    )
  }
  on.exit(mizu::mizu_cancel(task), add = TRUE, after = FALSE)
  out <- mizu::mizu_collect(task)
  names(out) <- result_names
  out
}

#' Simulate a single data set repeatedly
#'
#' Simulates one data set `n` times on the workers of a plan and records the
#' replicate number in each result with [mutate_sims()]. Use a model with
#' random effects (`$OMEGA`, `$SIGMA`) or a `summary` function that
#' introduces variability; otherwise every replicate is identical.
#'
#' @param plan A plan from [mrgsim_plan()], or a compiled model object for a
#'   one-off run. See [mrgsim_batch()].
#' @param data A single data frame, matrix, or event object.
#' @param n Positive integer number of replicates.
#' @param seed Optional integer seed. Replicate `i` gets its own random
#'   stream, independent of worker count and scheduling.
#' @param name Name of the replicate column added to each result.
#' @param model A model object to use in place of the plan's model.
#' @param ...,workers,summary,pool For a one-off run (`plan` is a model object),
#'   see [mrgsim_plan()] and [mrgsim_batch()].
#' @return A list of `n` results in replicate order. Each result is an
#'   `mrgsims` object with an integer column `name` (or the value of
#'   `summary` applied to such an object). The replicate column is added
#'   before `summary` is called.
#' @examples
#' \dontrun{
#' mod <- house()
#' out <- mrgsim_replicate(mod, ev(amt = 100), n = 20, seed = 1, workers = 2)
#' sims <- dplyr::bind_rows(lapply(out, as.data.frame))
#' }
#' @seealso [mrgsim_batch()], [mutate_sims()]
#' @md
#' @export
mrgsim_replicate <- function(plan, data, n, seed = NULL, name = "rep", ...,
                             model = NULL, workers = 2L, summary = NULL,
                             pool = NULL) {
  check_no_model(plan, model)
  if(!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1 ||
     n != floor(n)) {
    stop("`n` must be a positive integer.", call. = FALSE)
  }
  if(!is.character(name) || length(name) != 1L || !nzchar(name)) {
    stop("`name` must be a single non-empty string.", call. = FALSE)
  }
  if(!(is.data.frame(data) || is.matrix(data) || methods::is(data, "ev"))) {
    stop("`data` must be a data frame, matrix, or event object.", call. = FALSE)
  }
  owned <- is.mrgmod(plan)
  plan <- resolve_plan(
    plan, data,
    ...length() > 0L || !missing(workers) || !missing(summary) || !missing(pool),
    !missing(workers), ..., workers = workers, summary = summary, pool = pool
  )
  if(owned) on.exit(close(plan), add = TRUE)
  if(!inherits(plan, "mrgsim_plan") || is.null(plan$handle$pool)) {
    stop("`plan` must be an open simulation plan.", call. = FALSE)
  }
  task <- mizu::mizu_map(
    plan$handle$pool, seq_len(n), simulate_replicate_item, data = data,
    model = batch_model(plan, model), args = plan$args,
    summarize = plan$summary, name = name, .seed = seed
  )
  on.exit(mizu::mizu_cancel(task), add = TRUE, after = FALSE)
  mizu::mizu_collect(task)
}

#' @export
close.mrgsim_plan <- function(con, ...) {
  # A plan that shares a pool leaves the workers running.
  if(isTRUE(con$owns) && !is.null(con$handle)) close(con$handle)
  con$handle <- NULL
  con$prepared <- NULL
  invisible(NULL)
}

validate_batch_data <- function(data) {
  if(!is.list(data) || is.data.frame(data) ||
     !all(vapply(data, function(x) is.data.frame(x) || is.matrix(x) ||
                   methods::is(x, "ev"), logical(1)))) {
    stop("`data` must be a list of data frames, matrices, or event objects.",
         call. = FALSE)
  }
}

simulate_batch_item <- function(data, model, args, summarize) {
  if(inherits(model, "packmod")) loadNamespace(model@package)
  out <- do.call(mrgsim, c(list(x = model, data = data), args))
  if(is.null(summarize)) return(out)
  if(!"package:mrgsolve" %in% search()) {
    suppressPackageStartupMessages(library("mrgsolve"))
  }
  summarize(out)
}

simulate_replicate_item <- function(rep, data, model, args, summarize, name) {
  if(inherits(model, "packmod")) loadNamespace(model@package)
  out <- do.call(mrgsim, c(list(x = model, data = data), args))
  out <- do.call(mrgsolve::mutate_sims, c(list(out), stats::setNames(list(rep), name)))
  if(is.null(summarize)) return(out)
  if(!"package:mrgsolve" %in% search()) {
    suppressPackageStartupMessages(library("mrgsolve"))
  }
  summarize(out)
}
