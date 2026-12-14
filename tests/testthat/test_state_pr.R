make_state_pr_model <- function(set_actions = TRUE, terminal_stage = TRUE, branch_pr = c(0.5, 0.5)) {
  w <- memory_mdp_writer(get_log = FALSE, check = FALSE)
  w$set_weights("Reward")
  w$process()
  w$stage()
  w$state(label = "start_a")
  w$action(weights = 1, id = c(0, 1), pr = branch_pr, end = TRUE)
  w$action(weights = 1, id = 0, pr = 1, end = TRUE)
  w$end_state()
  w$state(label = "start_b")
  w$action(weights = 1, id = c(0, 1), pr = c(0.25, 0.75), end = TRUE)
  w$end_state()
  w$end_stage()
  if (terminal_stage) {
    w$stage()
    w$state(label = "left")
    w$action(weights = 1, id = c(0, 1), pr = c(0.5, 0.5), end = TRUE)
    w$action(weights = 1, id = 0, pr = 1, end = TRUE)
    w$end_state()
    w$state(label = "right")
    w$action(weights = 1, id = c(0, 1), pr = c(0.2, 0.8), end = TRUE)
    w$end_state()
    w$state(label = "unreachable")
    w$action(weights = 1, id = 1, pr = 1, end = TRUE)
    w$end_state()
    w$end_stage()
    w$stage()
    w$state(label = "end_a", end = TRUE)
    w$state(label = "end_b", end = TRUE)
    w$end_stage()
  }
  w$end_process()
  mdp <- w$close_writer()
  if (set_actions) {
    ids <- mdp$ptr$getStateIdsStages(if (terminal_stage) c("0", "1") else "0")
    set_policy(mdp, data.frame(s_id = ids, a_idx = 0L))
  }
  mdp
}

state_pr_initial <- function(mdp) {
  data.frame(s_id = mdp$ptr$getStateIdsStages("0"), pr = c(0.4, 0.6))
}

test_that("state probabilities accumulate all incoming contributions", {
  mdp <- make_state_pr_model()
  run_calc_weights(mdp, "Reward", term_values = c(3, 5))
  before <- get_policy(mdp)
  result <- get_state_pr(mdp, state_pr_initial(mdp))
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("s_id", "state_str", "state_label", "pr"))
  expect_equal(result$s_id, seq_len(mdp$states) - 1L)
  expected <- c(start_a = 0.4, start_b = 0.6, left = 0.35, right = 0.65,
                unreachable = 0, end_a = 0.305, end_b = 0.695)
  expect_equal(result$pr, unname(expected[result$state_label]))
  expect_equal(get_policy(mdp), before)
  stages <- sub(",.*", "", result$state_str)
  expect_equal(as.numeric(tapply(result$pr, stages, sum)), rep(1, 3))
})

test_that("selected probabilities match full results and preserve request order", {
  mdp <- make_state_pr_model()
  initial_pr <- state_pr_initial(mdp)
  full <- get_state_pr(mdp, initial_pr)
  requests <- list(rev(full$s_id), mdp$ptr$getStateIdsStages("2"),
                   initial_pr$s_id, full$s_id[c(1, 5)], integer(0))
  for (ids in requests) {
    expect_equal(get_state_pr(mdp, initial_pr, ids), full[match(ids, full$s_id), ])
  }
  expect_equal(get_state_pr(mdp, initial_pr, initial_pr$s_id)$pr, c(0.4, 0.6))
})

test_that("probabilities reflect policy changes and omitted initial states", {
  mdp <- make_state_pr_model()
  initial_pr <- state_pr_initial(mdp)
  set_policy(mdp, data.frame(s_id = initial_pr$s_id[1], a_idx = 1L))
  result <- get_state_pr(mdp, initial_pr)
  expect_equal(result$pr[result$state_label == "end_a"], 0.365)
  expect_equal(result$pr[result$state_label == "end_b"], 0.635)
  # Select the deterministic branch twice to obtain a deterministic path.
  middle_id <- result$s_id[result$state_label == "left"]
  set_policy(mdp, data.frame(s_id = middle_id, a_idx = 1L))
  initial_pr <- initial_pr[1, ]
  initial_pr$pr <- 1
  result <- get_state_pr(mdp, initial_pr)
  expect_equal(result$pr[result$state_label == "start_b"], 0)
  expect_equal(result$pr[result$state_label == "left"], 1)
  expect_equal(result$pr[result$state_label == "end_a"], 1)
})

test_that("initial distributions and requested ids are validated", {
  mdp <- make_state_pr_model()
  initial_pr <- state_pr_initial(mdp)
  expect_error(get_state_pr(list(), initial_pr), "loaded HMDP")
  expect_error(get_state_pr(mdp, data.frame()), "nonempty data frame")
  for (bad in list(c(0.4, NA), c(0.4, Inf), c(0.4, -0.1), c("0.4", "0.6"))) {
    invalid <- initial_pr
    invalid$pr <- bad
    expect_error(get_state_pr(mdp, invalid), "finite and nonnegative")
  }
  invalid <- initial_pr
  invalid$pr <- c(0.4, 0.4)
  expect_error(get_state_pr(mdp, invalid), "sum to one")
  invalid$pr <- c(0.4, 0.6 + 1e-10)
  expect_equal(sum(get_state_pr(mdp, invalid, invalid$s_id)$pr), 1 + 1e-10)
  for (bad in list(c(NA, 1), c(Inf, 1), c(-1, 1), c(0.5, 1),
                   c(0, 0), c(0, mdp$states), c("0", "1"))) {
    invalid <- initial_pr
    invalid$s_id <- bad
    expect_error(get_state_pr(mdp, invalid), "unique, whole state ids")
    expect_error(get_state_pr(mdp, initial_pr, bad), "unique, whole state ids")
  }
  invalid <- data.frame(s_id = mdp$ptr$getStateIdsStages("2")[1], pr = 1)
  expect_error(get_state_pr(mdp, invalid), "founder stage zero")
})

test_that("policy validation includes states beyond the early stopping point", {
  mdp <- make_state_pr_model(set_actions = FALSE)
  initial_pr <- state_pr_initial(mdp)
  expect_error(get_state_pr(mdp, initial_pr), "Invalid or unset policy")
  expect_error(get_state_pr(mdp, initial_pr, initial_pr$s_id), "Invalid or unset policy")
  mdp <- make_state_pr_model()
  unreachable <- get_state_pr(mdp, state_pr_initial(mdp))
  id <- unreachable$s_id[unreachable$state_label == "unreachable"]
  set_policy(mdp, data.frame(s_id = id, a_idx = 99L))
  expect_error(get_state_pr(mdp, initial_pr, initial_pr$s_id), "Invalid or unset policy")
  expect_error(get_state_pr(mdp, initial_pr, integer(0)), "Invalid or unset policy")
})

test_that("unsupported horizons and hierarchy are rejected", {
  mdp <- make_state_pr_model(terminal_stage = FALSE)
  expect_error(get_state_pr(mdp, state_pr_initial(mdp)), "finite horizon")
  # Also exercise the C++ guard when bypassing the R wrapper.
  expect_error(mdp$ptr$get_state_pr(0L, 1, 0L), "finite horizon")
  w <- memory_mdp_writer(get_log = FALSE)
  w$set_weights("Reward")
  w$process()
  w$stage()
  w$state()
  w$action(weights = 0, prob = c(2, 0, 1))
  w$process()
  w$stage()
  w$state()
  w$action(weights = 0, prob = c(0, 0, 1), end = TRUE)
  w$end_state()
  w$end_stage()
  w$end_process()
  w$end_action()
  w$end_state()
  w$end_stage()
  w$stage()
  w$state(end = TRUE)
  w$end_stage()
  w$end_process()
  mdp <- w$close_writer()
  expect_error(get_state_pr(mdp, data.frame(s_id = 0, pr = 1)), "hierarchical")
  expect_error(mdp$ptr$get_state_pr(0L, 1, 0L), "hierarchical")
})


test_that("selected transition probabilities and direct C++ inputs are validated", {
  for (pr in list(c(0.4, 0.4), c(-0.2, 1.2), c(NaN, 1), c(Inf, 0))) {
    mdp <- make_state_pr_model(branch_pr = pr)
    expect_error(get_state_pr(mdp, state_pr_initial(mdp)), "probabilities")
  }
  mdp <- make_state_pr_model()
  initial_pr <- state_pr_initial(mdp)
  ids <- as.integer(initial_pr$s_id)
  expect_error(mdp$ptr$get_state_pr(ids, 1, ids), "equal, nonzero lengths")
  expect_error(mdp$ptr$get_state_pr(c(ids[1], ids[1]), c(0.4, 0.6), ids), "unique")
  expect_error(mdp$ptr$get_state_pr(ids, c(-0.1, 1.1), ids), "nonnegative")
  expect_error(mdp$ptr$get_state_pr(ids, c(0.2, 0.2), ids), "sum to one")
  expect_error(mdp$ptr$get_state_pr(ids, c(0.4, 0.6), c(ids[1], ids[1])), "unique")
  expect_error(mdp$ptr$get_state_pr(ids, c(0.4, 0.6), as.integer(mdp$states)), "out of range")
})

test_that("external processes are rejected before attempting to load them", {
  prefix <- tempfile("state_pr_external_")
  on.exit(unlink(Sys.glob(paste0(prefix, "*"))))
  w <- binary_mdp_writer(prefix, get_log = FALSE)
  w$set_weights("Reward")
  w$process()
  w$stage()
  w$state()
  w$include_process(prefix = paste0(prefix, "missing_"), weights = 0,
                    prob = c(2, 0, 1), term_states = 1)
  w$stage()
  w$state()
  w$action(weights = 0, prob = c(0, 0, 1), end = TRUE)
  w$end_state()
  w$end_stage()
  w$end_include_process()
  w$end_state()
  w$end_stage()
  w$stage()
  w$state(end = TRUE)
  w$end_stage()
  w$end_process()
  w$close_writer()
  mdp <- load_mdp(prefix, get_log = FALSE)
  expect_error(get_state_pr(mdp, data.frame(s_id = 0, pr = 1)), "external processes")
  expect_error(mdp$ptr$get_state_pr(0L, 1, 0L), "external processes")
})
