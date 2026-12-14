# Auto Fit's search in worker processes (tam#41680).
#
# exp_auto_fit plans its search as a task list (auto_fit_plan). With parallel_trials = 1 the tasks run
# one at a time in this R process (auto_fit_dispatch). With 2 or more they run in that many
# callr::r_session workers: the parent hands each idle worker the first task whose dependency (the
# model's feature selection) has finished, reads the results as they come back, calls the callbacks,
# and keeps the speeds the time budget needs (run$speed). The workers stop themselves at the time
# limit like a sequential run; the parent kills the ones still running 5 seconds after it, and at
# once on Stop. When the workers cannot be used the run goes on one at a time (spec 2.7).

AUTO_FIT_WORKER_INIT_SECONDS <- 60 # A worker that is not ready by then failed to start.
AUTO_FIT_POLL_MS <- 200L # How long the parent waits for a result before it checks the stop signals again.
AUTO_FIT_KILL_GRACE_SECONDS <- 5 # How long running tasks get after the time limit to stop themselves.
AUTO_FIT_WORKER_CLOSE_GRACE_MS <- 1000L # How long a closing worker gets to quit before it is killed.
AUTO_FIT_MAX_WORKER_REPLACEMENTS <- 1L # Crashed workers replaced before the rest runs one at a time.
AUTO_FIT_WORKER_CRASHED_MESSAGE <- "The worker process stopped unexpectedly."

# What a worker keeps between tasks: the run it read at start-up.
AUTO_FIT_WORKER_STATE <- new.env(parent = emptyenv())

#' Run the plan one at a time or in worker processes, and close the workers before returning.
#' @param run The run context built in exp_auto_fit (threads_per_trial is set here).
#' @param plan The task list from auto_fit_plan.
#' @param parallel_trials exp_auto_fit's argument: how many candidates to try at once.
#' @param threads exp_auto_fit's argument: NULL or the total thread count.
#' @param announce_plan function(concurrency) that sends the "plan" phase with the concurrency used.
#' @return auto_fit_dispatch's list plus concurrency (the number of workers, 1 when one at a time),
#'   threads_per_trial (NULL or a count) and fallback_reason (NA, "callr_unavailable",
#'   "worker_start_failed" or "worker_crashed").
#' @noRd
auto_fit_run_plan <- function(run, plan, parallel_trials, threads, announce_plan) {
  wanted <- min(as.integer(parallel_trials), nrow(plan))
  if (wanted < 2L) return(auto_fit_run_sequential(run, plan, threads, announce_plan, NA_character_))
  if (!auto_fit_callr_available()) return(auto_fit_run_sequential(run, plan, threads, announce_plan, "callr_unavailable"))
  total_threads <- if (is.null(threads)) auto_fit_available_cores() else threads
  run$threads_per_trial <- auto_fit_threads_per_trial(total_threads, wanted)
  pool <- auto_fit_worker_pool(run)
  on.exit(auto_fit_pool_close(pool), add = TRUE) # Also on an error: no worker outlives the run.
  auto_fit_pool_start(pool, wanted)
  started <- pool$size
  reason <- if (started < wanted) "worker_start_failed" else NA_character_
  if (started == 0L) return(auto_fit_run_sequential(run, plan, threads, announce_plan, reason))
  announce_plan(started)
  auto_fit_dispatch_parallel(run, plan, pool, threads, announce_plan, reason)
}

#' Run the plan (or what is left of it) one at a time in this R process.
#' @param state Where to start (auto_fit_dispatch_state); the whole plan by default.
#' @noRd
auto_fit_run_sequential <- function(run, plan, threads, announce_plan, reason,
                                    state = auto_fit_dispatch_state(plan)) {
  run$threads_per_trial <- auto_fit_threads_per_trial(threads, 1L)
  announce_plan(1L)
  dispatched <- auto_fit_dispatch(run, plan, auto_fit_inprocess_executor, state)
  c(dispatched, list(concurrency = 1L, threads_per_trial = run$threads_per_trial, fallback_reason = reason))
}

#' Whether callr can be loaded. A function of its own so a test can replace it.
#' @noRd
auto_fit_callr_available <- function() {
  requireNamespace("callr", quietly = TRUE)
}

#' The cores this R process may use: parallelly's count when installed (it honors the limits of
#' containers and schedulers), otherwise parallel's.
#' @noRd
auto_fit_available_cores <- function() {
  cores <- if (requireNamespace("parallelly", quietly = TRUE)) parallelly::availableCores() else parallel::detectCores()
  max(1L, as.integer(cores[[1]]), na.rm = TRUE)
}

#' How a worker loads the same exploratory as this process: from the source tree when this one was
#' loaded with pkgload (devtools, tests), otherwise from the library it was loaded from.
#' @return list(path, dev).
#' @noRd
auto_fit_worker_package <- function() {
  ns <- asNamespace("exploratory")
  list(path = getNamespaceInfo(ns, "path"), dev = exists(".__DEVTOOLS__", envir = ns, inherits = FALSE))
}

#' Start-up of a worker: load the package, then read the run (auto_fit_worker_setup). callr sends
#' the function without its environment, so it reaches the package through asNamespace.
#' @return The worker's process id.
#' @noRd
auto_fit_worker_init <- function(package_path, dev, run_file) {
  if (dev) {
    suppressMessages(pkgload::load_all(package_path, quiet = TRUE, export_all = FALSE, helpers = FALSE,
                                       attach_testthat = FALSE))
  } else {
    suppressMessages(library("exploratory", lib.loc = dirname(package_path), character.only = TRUE))
  }
  asNamespace("exploratory")$auto_fit_worker_setup(run_file)
}

#' Keep the run a worker reads at start-up (callbacks removed, speeds sent with each task).
#' @noRd
auto_fit_worker_setup <- function(run_file) {
  run <- readRDS(run_file)
  run$speed <- new.env()
  assign("run", run, envir = AUTO_FIT_WORKER_STATE)
  Sys.getpid()
}

#' What the parent asks a worker to run for one task. A thin call into the package, which the
#' worker loaded at start-up; callr sends the function without its environment.
#' @noRd
auto_fit_worker_call <- function(job) {
  asNamespace("exploratory")$auto_fit_worker_run(job)
}

#' Run one task in a worker with the speeds the parent sent (spec 2.6).
#' @param job The task's job (auto_fit_candidate_job, or list(task, specs) for a select task) with
#'   speed: model -> the parent's latest speed of that model.
#' @return What auto_fit_inprocess_executor returns, plus speed: model -> what this task measured
#'   (auto_fit_speed_changes), an empty list when nothing.
#' @noRd
auto_fit_worker_run <- function(job) {
  run <- get("run", envir = AUTO_FIT_WORKER_STATE)
  run$speed <- list2env(if (is.null(job$speed)) list() else job$speed, envir = new.env())
  out <- auto_fit_inprocess_executor(run, job)
  model_name <- job$task$model
  measured <- if (exists(model_name, envir = run$speed, inherits = FALSE)) get(model_name, envir = run$speed) else NULL
  changes <- auto_fit_speed_changes(model_name, job$speed[[model_name]], measured)
  out$speed <- if (is.null(changes)) list() else stats::setNames(list(changes), model_name)
  out
}

#' What a task measured of a model's speed, against what the parent sent with it.
#' @param sent,measured The model's speed before and after the task (NULL when none).
#' @return NULL when nothing changed. For CatBoost, list(by_depth) with only the depths that changed,
#'   so the parent keeps the depths other workers measured meanwhile; otherwise the measured speed.
#' @noRd
auto_fit_speed_changes <- function(model_name, sent, measured) {
  if (is.null(measured) || identical(measured, sent)) return(NULL)
  if (model_name != "catboost") return(measured)
  before <- if (is.null(sent)) numeric(0) else sent$by_depth
  after <- measured$by_depth
  changed <- !names(after) %in% names(before) | after != before[names(after)]
  changed[is.na(changed)] <- TRUE
  if (!any(changed)) return(NULL)
  list(by_depth = after[changed])
}

#' Take what a task measured (auto_fit_speed_changes) into the run's speeds: CatBoost's by depth.
#' @noRd
auto_fit_speed_merge <- function(run, model_name, changes) {
  if (model_name == "catboost") {
    current <- run$speed$catboost
    by_depth <- if (is.null(current)) numeric(0) else current$by_depth
    by_depth[names(changes$by_depth)] <- changes$by_depth
    changes <- list(by_depth = by_depth)
  }
  assign(model_name, changes, envir = run$speed)
  invisible(NULL)
}

#' Start up to n workers and wait (at most AUTO_FIT_WORKER_INIT_SECONDS) until each has read the run.
#' @param run_file The run's RDS file.
#' @return The started sessions (a list); the ones that failed are killed.
#' @noRd
auto_fit_start_workers <- function(n, run_file) {
  package <- auto_fit_worker_package()
  options <- callr::r_session_options(supervise = TRUE)
  # callr 3.8.0's r_session ignores options$supervise and passes only options$extra on to processx.
  # Without the supervisor, workers outlive a killed runner until their task ends (tam#41680 Phase 0 D).
  options$extra <- c(options$extra, list(supervise = TRUE))
  options$env <- c(options$env, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  deadline <- Sys.time() + AUTO_FIT_WORKER_INIT_SECONDS
  ms_left <- function() max(0L, as.integer(1000 * as.numeric(difftime(deadline, Sys.time(), units = "secs"))))
  sessions <- list()
  ready <- logical(0)
  done <- FALSE
  # The sessions not returned are killed, all of them after an error part way (an interrupt).
  on.exit(for (s in if (done) sessions[!ready] else sessions) if (!is.null(s)) auto_fit_kill_session(s), add = TRUE)
  sessions <- lapply(seq_len(n), function(i) {
    tryCatch(callr::r_session$new(options = options, wait = FALSE), error = function(e) NULL)
  })
  ready <- rep(FALSE, length(sessions))
  # The start-up message of each session, then the init call.
  ready[] <- vapply(sessions, function(s) {
    if (is.null(s)) return(FALSE)
    tryCatch({
      if (s$poll_process(ms_left()) != "ready" || !identical(as.integer(s$read()$code), 201L)) return(FALSE)
      s$call(auto_fit_worker_init, list(package$path, package$dev, run_file))
      TRUE
    }, error = function(e) FALSE)
  }, logical(1))
  ready[ready] <- vapply(sessions[ready], function(s) {
    tryCatch({
      if (s$poll_process(ms_left()) != "ready") return(FALSE)
      auto_fit_drain_output(s)
      r <- s$read()
      identical(as.integer(r$code), 200L) && is.null(r$error)
    }, error = function(e) FALSE)
  }, logical(1))
  done <- TRUE
  sessions[ready]
}

#' Throw away what a worker wrote to its own stdout and stderr. callr sends a call's output to files,
#' but R prints the call's "Warning messages:" at top level, into pipes nobody else reads; a full
#' pipe would block the worker before it reports the call done.
#' @noRd
auto_fit_drain_output <- function(session) {
  tryCatch({
    session$read_output_lines()
    session$read_error_lines()
  }, error = function(e) NULL)
  invisible(NULL)
}

#' Kill a worker session; an already finished one is left as it is.
#' @noRd
auto_fit_kill_session <- function(session) {
  tryCatch(if (session$is_alive()) session$kill(), error = function(e) NULL)
  invisible(NULL)
}

#' The worker pool of a run, before its workers start: the run written for the workers.
#' @return An environment: sessions (one per slot), jobs (the running job of each slot, NULL when
#'   idle), size (the workers that started), run_file, crashes, draining (no new task to the workers:
#'   the rest runs one at a time).
#' @noRd
auto_fit_worker_pool <- function(run) {
  pool <- new.env()
  pool$run_file <- tempfile(fileext = ".rds")
  pool$sessions <- list()
  pool$jobs <- list()
  pool$size <- 0L
  pool$crashes <- 0L
  pool$draining <- FALSE
  worker_run <- run
  worker_run[c("progress_callback", "cancel_callback", "phase_callback", "speed")] <- NULL
  saveRDS(worker_run, pool$run_file)
  pool
}

#' Start up to n workers of a pool.
#' @noRd
auto_fit_pool_start <- function(pool, n) {
  pool$sessions <- auto_fit_start_workers(n, pool$run_file)
  pool$jobs <- vector("list", length(pool$sessions))
  pool$size <- length(pool$sessions)
  invisible(pool)
}

#' Close every worker (killing one that does not quit) and remove the run's file. Safe to call twice.
#' @noRd
auto_fit_pool_close <- function(pool) {
  for (s in pool$sessions) {
    if (is.null(s)) next
    tryCatch(s$close(grace = AUTO_FIT_WORKER_CLOSE_GRACE_MS), error = function(e) NULL)
    auto_fit_kill_session(s)
  }
  pool$sessions <- list()
  pool$jobs <- list()
  unlink(pool$run_file)
  invisible(NULL)
}

#' The slots with a live, idle worker.
#' @noRd
auto_fit_pool_idle <- function(pool) {
  if (pool$draining) return(integer(0))
  which(vapply(seq_along(pool$sessions), function(i) !is.null(pool$sessions[[i]]) && is.null(pool$jobs[[i]]), logical(1)))
}

#' The slots running a task.
#' @noRd
auto_fit_pool_busy <- function(pool) {
  which(!vapply(pool$jobs, is.null, logical(1)))
}

#' Hand a job to the worker of a slot.
#' @noRd
auto_fit_pool_submit <- function(pool, slot, job) {
  pool$sessions[[slot]]$call(auto_fit_worker_call, list(job))
  pool$jobs[[slot]] <- job
  invisible(NULL)
}

#' Wait up to wait_ms for results and read the ones that came back.
#' @return A list of list(job, result) for a finished task, list(job, error) for an R error the task
#'   raised, list(job, crashed = TRUE) for a worker that died. A crashed worker is replaced once;
#'   after that the pool drains (spec 2.7).
#' @noRd
auto_fit_pool_collect <- function(pool, wait_ms) {
  busy <- auto_fit_pool_busy(pool)
  if (length(busy) == 0) return(list())
  processx::poll(lapply(pool$sessions[busy], function(s) s$get_poll_connection()), wait_ms)
  out <- list()
  for (slot in busy) {
    session <- pool$sessions[[slot]]
    auto_fit_drain_output(session)
    r <- tryCatch(session$read(), error = function(e) NULL)
    if (is.null(r) && session$is_alive()) next # Still running.
    if (identical(as.integer(r$code), 301L)) next # A message the task sent; it is still running.
    job <- pool$jobs[[slot]]
    pool$jobs[slot] <- list(NULL)
    code <- if (is.null(r)) NA_integer_ else as.integer(r$code)
    if (identical(code, 200L) && is.null(r$error)) {
      out[[length(out) + 1L]] <- list(job = job, result = r$result)
    } else if (identical(code, 200L) && session$is_alive()) {
      out[[length(out) + 1L]] <- list(job = job, error = conditionMessage(r$error))
    } else {
      out[[length(out) + 1L]] <- list(job = job, crashed = TRUE)
      auto_fit_pool_replace_crashed(pool, slot)
    }
  }
  out
}

#' After a worker died: start a replacement the first time, otherwise stop handing tasks to the workers.
#' @noRd
auto_fit_pool_replace_crashed <- function(pool, slot) {
  auto_fit_kill_session(pool$sessions[[slot]])
  pool$crashes <- pool$crashes + 1L
  replacement <- if (pool$crashes <= AUTO_FIT_MAX_WORKER_REPLACEMENTS) auto_fit_start_workers(1L, pool$run_file) else list()
  if (length(replacement) == 1L) {
    pool$sessions[[slot]] <- replacement[[1]]
  } else {
    pool$sessions[slot] <- list(NULL)
    pool$draining <- TRUE
  }
  invisible(NULL)
}

#' Kill the workers running a task.
#' @return The jobs they were running.
#' @noRd
auto_fit_pool_kill_busy <- function(pool) {
  busy <- auto_fit_pool_busy(pool)
  jobs <- pool$jobs[busy]
  for (slot in busy) {
    auto_fit_kill_session(pool$sessions[[slot]])
    pool$sessions[slot] <- list(NULL)
    pool$jobs[slot] <- list(NULL)
  }
  jobs
}

#' Take one task's outcome into the dispatch state, and call the progress callback for a candidate
#' as auto_fit_evaluate_candidate does in a sequential run.
#' @param outcome list(job, result), list(job, error), list(job, crashed = TRUE), or list(job,
#'   killed = TRUE, incomplete_reason) for a task the parent killed.
#' @noRd
auto_fit_absorb_outcome <- function(run, state, outcome) {
  task <- outcome$job$task
  result <- outcome$result
  for (model_name in names(result$speed)) auto_fit_speed_merge(run, model_name, result$speed[[model_name]])
  if (task$kind == "select") {
    # A selection that did not finish keeps every candidate, as one that saw no fold does.
    kept <- if (is.null(result)) outcome$job$specs else result$selected
    return(auto_fit_store_selection(run, state, task$model, kept))
  }
  evaluated <- result
  if (is.null(evaluated)) {
    error <- if (isTRUE(outcome$crashed)) AUTO_FIT_WORKER_CRASHED_MESSAGE else if (!is.null(outcome$error)) outcome$error else NA_character_
    evaluated <- auto_fit_candidate_result(run, task$model, outcome$job$params, outcome$job$specs, task$seed,
                                           task$candidate_index, task$kind, numeric(0), numeric(0), list(), list(),
                                           NULL, error, outcome$job$dispatched_at,
                                           incomplete_reason = if (is.null(outcome$incomplete_reason)) NA_character_ else outcome$incomplete_reason)
  }
  if (!is.null(run$progress_callback)) run$progress_callback(c(evaluated$row, list(trial = task$candidate_index - 1L)))
  state$rows[[task$candidate_index]] <- evaluated$row
  state$recipes[[task$candidate_index]] <- evaluated$recipe
  state
}

#' The first pending task whose dependency (its model's feature selection) has finished, or NULL.
#' @noRd
auto_fit_next_ready <- function(plan, pending, finished) {
  for (i in pending) {
    dep <- plan$depends_on[[i]]
    if (is.na(dep) || finished[[dep]]) return(i)
  }
  NULL
}

#' The first ready task the start gate lets start (auto_fit_candidate_may_start). The ready tasks it
#' refuses leave pending for not_started, so a later model's cheaper trial can still start.
#' @return list(i (the plan row, NULL when none), state).
#' @noRd
auto_fit_next_startable <- function(run, plan, state, finished) {
  repeat {
    i <- auto_fit_next_ready(plan, state$pending, finished)
    if (is.null(i) || auto_fit_candidate_may_start(state$rows, as.list(plan[i, , drop = FALSE]), auto_fit_seconds_left(run))) {
      return(list(i = i, state = state))
    }
    state$pending <- setdiff(state$pending, i)
    state$not_started <- c(state$not_started, i)
  }
}

#' Run the plan's tasks in the workers of a pool (spec 2.3). Hands each idle worker the first ready
#' task the start gate lets start (auto_fit_next_startable), takes the results in as they come back, and stops on the time limit (5 seconds' grace, then
#' kill) or Stop (kill at once). When the pool drains after a second crash, the rest runs one at a time.
#' @param reason The fallback reason so far (NA, or "worker_start_failed" when fewer workers started).
#' @return As auto_fit_run_plan.
#' @noRd
auto_fit_dispatch_parallel <- function(run, plan, pool, threads, announce_plan, reason) {
  state <- auto_fit_dispatch_state(plan)
  finished <- rep(FALSE, nrow(plan))
  setup_tasks <- which(plan$kind %in% c("baseline", "select"))
  end_reason <- NULL
  kill_at <- NULL
  elapsed_now <- function() as.numeric(difftime(Sys.time(), run$started, units = "secs"))
  should_stop <- function() auto_fit_should_stop(run$started, run$time_limit, run$cancel_callback)
  take_in <- function(outcomes) {
    for (outcome in outcomes) {
      state <<- auto_fit_absorb_outcome(run, state, outcome)
      finished[[outcome$job$plan_row]] <<- TRUE
    }
    if (is.na(state$setup_end_seconds) && all(finished[setup_tasks])) state$setup_end_seconds <<- elapsed_now()
  }
  repeat {
    if (is.null(end_reason)) {
      for (slot in auto_fit_pool_idle(pool)) {
        if (is.null(auto_fit_next_ready(plan, state$pending, finished))) break
        if (should_stop()) {
          end_reason <- auto_fit_end_reason(run$cancel_callback)
          break
        }
        startable <- auto_fit_next_startable(run, plan, state, finished)
        state <- startable$state
        i <- startable$i
        if (is.null(i)) break
        task <- as.list(plan[i, , drop = FALSE])
        if (task$kind == "select") {
          auto_fit_announce_phase(run, "feature_selection", task$model)
          job <- list(task = task, specs = auto_fit_model_features(run$feature_specs, task$model))
        } else {
          built <- auto_fit_candidate_job(run, state, task)
          state <- built$state
          job <- built$job
        }
        job$plan_row <- i
        job$speed <- as.list(run$speed)
        job$dispatched_at <- Sys.time()
        auto_fit_pool_submit(pool, slot, job)
        state$pending <- setdiff(state$pending, i)
      }
    }
    if (length(auto_fit_pool_busy(pool)) == 0) {
      if (pool$draining && is.null(end_reason) && length(state$pending) > 0) {
        # A second crash (spec 2.7): close the workers and run the rest one at a time.
        auto_fit_pool_close(pool)
        return(auto_fit_run_sequential(run, plan, threads, announce_plan, "worker_crashed", state))
      }
      break # Every task ran, the run stopped, or nothing left can run.
    }
    take_in(auto_fit_pool_collect(pool, AUTO_FIT_POLL_MS))
    if (is.null(end_reason) && length(auto_fit_pool_busy(pool)) > 0 && should_stop()) {
      end_reason <- auto_fit_end_reason(run$cancel_callback)
    }
    if (!is.null(end_reason)) {
      if (is.null(kill_at)) {
        kill_at <- Sys.time() + if (identical(end_reason, "stopped")) 0 else AUTO_FIT_KILL_GRACE_SECONDS
      }
      if (Sys.time() >= kill_at) {
        take_in(lapply(auto_fit_pool_kill_busy(pool), function(job) list(job = job, killed = TRUE, incomplete_reason = end_reason)))
      }
    }
  }
  if (is.na(state$setup_end_seconds)) state$setup_end_seconds <- elapsed_now()
  list(rows = state$rows, recipes = state$recipes, selection = state$selection,
       setup_end_seconds = state$setup_end_seconds, end_reason = auto_fit_gate_end_reason(run, state, end_reason),
       concurrency = pool$size, threads_per_trial = run$threads_per_trial,
       fallback_reason = if (pool$draining) "worker_crashed" else reason)
}
