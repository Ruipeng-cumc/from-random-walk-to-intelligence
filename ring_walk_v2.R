# Hidden ring search | Base R, no packages required
# Source this file once. Nothing trains until you call run_study().
#
# source("ring_walk_v2.R")
# ring_check()
# study <- run_study(n_train = 10, n_test = 10)
# compare_policies(study, "Radius")
# study$summary
# head(study$training)
# head(replay(study, "Memory", 1), 12)
# saveRDS(study, "ring_pilot.rds")

# 1. Environment -------------------------------------------------------------
# The simulator knows the target. The policy never receives its coordinates.
# Use separate seeds for the training and test scenarios.
ring_scenarios <- function(n, inner = 95, outer = 105, seed = 9120, n_stars = 1) {
  stopifnot(n >= 1, n == floor(n), inner >= 0, outer > inner)
  axis <- seq.int(-floor(outer), floor(outer))
  grid <- expand.grid(x = axis, y = axis)
  d <- sqrt(grid$x^2 + grid$y^2)
  pool <- grid[d > 0 & d >= inner & d <= outer, ]
  stopifnot(n_stars >= 1, n_stars == floor(n_stars), n_stars <= nrow(pool))
  set.seed(seed)
  pick <- sample.int(nrow(pool), n, replace = TRUE)
  scenes <- data.frame(episode = seq_len(n), target_x = pool$x[pick],
             target_y = pool$y[pick], heading = sample.int(4, n, TRUE),
             inner = inner, outer = outer, action_seed = sample.int(1e8, n, TRUE))
  # Keep the original target, heading and action seed for paired experiments.
  # Draw extra targets without replacement, skipping the first target.
  if (n_stars > 1) {
    scenes$extra_stars <- I(lapply(pick, function(first) {
      j <- sample.int(nrow(pool) - 1, n_stars - 1)
      j <- j + (j >= first)
      paste(pool$x[j], pool$y[j], sep = ",")
    }))
  }
  scenes
}

# Heading indices run clockwise from north. Turn first, then move one unit.
ring_dx <- c(0, 1, 0, -1)
ring_dy <- c(1, 0, -1, 0)
ring_turns <- c(Left = -1, Forward = 0, Right = 1)
ring_models <- c("Random", "Radius", "Heading", "Memory")

# 2. Observations ------------------------------------------------------------
# All learners use uniform 6-unit radial bins. Distances >= 300 share a bin.
# This is an observation cap, NOT a wall. The origin has its own row.
# Heading adds 8 signed angle sectors. Memory adds 3 local visit bits.
ring_agent <- function(model, bin_width = 6, n_bins = 50) {
  stopifnot(model %in% ring_models, bin_width > 0, n_bins >= 1, n_bins == floor(n_bins))
  angles <- if (model %in% c("Heading", "Memory")) 8L else 1L
  masks <- if (model == "Memory") 8L else 1L
  # At the origin there is no radial direction, but memory can still vary.
  rows <- if (model == "Random") 1L else (1 + (n_bins + 1) * angles) * masks
  Q <- matrix(0, rows, 3, dimnames = list(NULL, names(ring_turns)))
  list(model = model, width = bin_width, bins = n_bins,
       angles = angles, masks = masks, Q = Q)
}

# The signed angle from the outward radius to the heading is positive
# counterclockwise. Sector 0 means outward, 2 and 6 tangential, 4 inward.
ring_observation <- function(agent, x, y, h, visited) {
  if (agent$model == "Random") return(1L)
  mask <- 0L
  if (agent$masks == 8L) {
    neighbors <- (h - 1 + ring_turns) %% 4 + 1
    keys <- paste(x + ring_dx[neighbors], y + ring_dy[neighbors], sep = ",")
    left <- !is.null(visited[[keys[1]]])
    front <- !is.null(visited[[keys[2]]])
    right <- !is.null(visited[[keys[3]]])
    mask <- 4 * left + 2 * front + right
  }
  if (x == 0 && y == 0) return(1 + mask)

  band <- min(floor(sqrt(x*x + y*y) / agent$width), agent$bins)
  sector <- 0L
  if (agent$angles == 8L) {
    dot <- x * ring_dx[h] + y * ring_dy[h]
    cross <- x * ring_dy[h] - y * ring_dx[h]
    angle <- atan2(cross, dot)
    sector <- floor(angle / (pi / 4) + 0.5) %% 8
  }
  # Pack the features into a one-based row number.
  1 + (1 + band * agent$angles + sector) * agent$masks + mask
}

# Reverse the row encoding for inspection only. NA means unavailable.
ring_decode <- function(agent, state) {
  index <- state - 1
  mask <- index %% agent$masks
  location <- index %/% agent$masks - 1
  band <- location %/% agent$angles
  distance_bin <- ifelse(location < 0, "origin",
    ifelse(band == agent$bins, paste0(">=", band * agent$width),
           sprintf("[%g,%g)", band * agent$width, (band + 1) * agent$width)))
  if (agent$model == "Random") distance_bin[] <- NA_character_
  angle <- c(0,45,90,135,180,-135,-90,-45)[location %% agent$angles + 1]
  angle[location < 0 | agent$angles == 1] <- NA_real_
  bits <- paste0(mask %/% 4, (mask %/% 2) %% 2, mask %% 2)
  if (agent$masks == 1) bits[] <- NA_character_
  data.frame(distance_bin, angle_deg = angle, visited_LFR = bits)
}

# 3. Decision and learning ---------------------------------------------------
# Break ties uniformly, including when every entry is still zero.
# A positive temperature selects softmax instead of epsilon-greedy.
ring_action <- function(values, epsilon, temperature = NULL) {
  if (!is.null(temperature)) {
    # Subtract the largest value to prevent exponential overflow.
    weights <- exp((values - max(values)) / temperature)
    return(sample.int(3, 1, prob = weights))
  }
  if (runif(1) < epsilon) return(sample.int(3, 1))
  best <- which(values == max(values))
  best[sample.int(length(best), 1)]
}

ring_episode <- function(agent, scenario, training = FALSE, trace = FALSE,
                         max_steps = 10000, alpha = 0.1, epsilon = 0.1,
                         gamma = 1, reward_step = -1, reward_goal = 100,
                         temperature = NULL) {
  if (!is.null(temperature)) {
    stopifnot(length(temperature) == 1, is.finite(temperature), temperature > 0)
  }
  extra <- scenario$extra_stars[[1]]
  stopifnot(nrow(scenario) == 1, max_steps >= 1, max_steps == floor(max_steps),
            alpha > 0, alpha <= 1, epsilon >= 0, epsilon <= 1,
            gamma >= 0, gamma <= 1, scenario$heading %in% 1:4)
  set.seed(scenario$action_seed)
  gx <- scenario$target_x
  gy <- scenario$target_y
  inner <- scenario$inner
  outer <- scenario$outer
  h <- scenario$heading
  x <- y <- 0
  Q <- agent$Q
  random <- agent$model == "Random"
  learn <- training && !random

  # Reset memory each episode. Only Memory can use it for decisions.
  # Other agents also log visits, strictly for evaluation.
  visited <- new.env(hash = TRUE, parent = emptyenv())
  visited[["0,0"]] <- TRUE
  state <- ring_observation(agent, x, y, h, visited)
  total <- max_distance <- ring_steps <- unique_ring <- revisits <- 0
  entry <- NA_integer_
  if (trace) {
    log <- matrix(NA_real_, max_steps, 12)
    colnames(log) <- c("step", "state_before", "action", "x", "y", "heading",
                       "radius", "reward", "in_ring", "revisit", "q_before", "q_after")
  }

  for (t in seq_len(max_steps)) {
    # Decide using only the current observation. Random ignores Q.
    a <- if (random) sample.int(3, 1) else ring_action(Q[state, ], epsilon, temperature)
    h <- (h - 1 + ring_turns[a]) %% 4 + 1
    x <- x + ring_dx[h]
    y <- y + ring_dy[h]

    # Only the exact target ends the search. Entering the ring pays nothing extra.
    key <- paste(x, y, sep = ",")
    hit <- (x == gx && y == gy) || (!is.null(extra) && key %in% extra)
    done <- hit || t == max_steps
    reward <- if (hit) reward_goal else reward_step
    total <- total + gamma^(t - 1) * reward

    # Measure the path after moving, including the final step.
    radius <- sqrt(x*x + y*y)
    max_distance <- max(max_distance, radius)
    old <- !is.null(visited[[key]])
    revisits <- revisits + old
    visited[[key]] <- TRUE
    inside <- radius >= inner && radius <= outer
    if (inside) {
      if (is.na(entry)) entry <- t
      ring_steps <- ring_steps + 1
      unique_ring <- unique_ring + !old
    }

    # The step limit is part of this task. Both terminal cases have zero continuation.
    if (!done) next_state <- ring_observation(agent, x, y, h, visited)
    before <- Q[state, a]
    if (learn) {
      target <- if (done) reward else reward + gamma * max(Q[next_state, ])
      Q[state, a] <- before + alpha * (target - before)
    }
    if (trace) {
      log[t, ] <- c(t, state, a, x, y, h, radius, reward, inside, old, before, Q[state, a])
    }
    if (done) break
    state <- next_state
  }

  path <- NULL
  if (trace) {
    path <- as.data.frame(log[seq_len(t), , drop = FALSE])
    path <- cbind(path, ring_decode(agent, path$state_before))
    path$action <- names(ring_turns)[path$action]
    path$heading <- c("N", "E", "S", "W")[path$heading]
    if (random) path$q_before <- path$q_after <- NA_real_
  }
  result <- data.frame(model = agent$model, scenario, steps = t, success = hit,
                       total_return = total, max_distance = max_distance,
                       first_entry = entry, ring_occupancy = ring_steps / t,
                       unique_ring_positions = unique_ring, revisit_rate = revisits / t)
  agent$Q <- Q
  list(agent = agent, result = result, path = path)
}

# 4. Matched training and frozen-policy evaluation ---------------------------
run_study <- function(n_train = 10, n_test = 10, seed = 9120,
                      inner = 95, outer = 105, max_steps = 10000,
                      bin_width = 6, n_bins = 50, alpha = 0.1, gamma = 1,
                      train_epsilon = 0.1, test_epsilon = 0.1,
                      reward_step = -1, reward_goal = 100,
                      train_stars = 1, test_stars = 1,
                      train_temperature = NULL, test_temperature = NULL,
                      models = ring_models) {
  stopifnot(length(models) > 0, all(models %in% ring_models), !anyDuplicated(models))
  train <- ring_scenarios(n_train, inner, outer, seed, train_stars)
  test <- ring_scenarios(n_test, inner, outer, seed + 1, test_stars)
  settings <- list(max_steps = max_steps, alpha = alpha, gamma = gamma,
                   reward_step = reward_step, reward_goal = reward_goal)
  agents <- list()
  training <- testing <- list()
  for (model in models) {
    agent <- ring_agent(model, bin_width, n_bins)
    if (model != "Random") {
      rows <- vector("list", n_train)
      for (i in seq_len(n_train)) {
        z <- do.call(ring_episode, c(list(agent, train[i, ], training = TRUE,
                                          epsilon = train_epsilon, temperature = train_temperature), settings))
        agent <- z$agent  # Carry only learned values into the next episode.
        rows[[i]] <- z$result
      }
      training[[model]] <- do.call(rbind, rows)
    }
    agents[[model]] <- agent
    rows <- lapply(seq_len(n_test), function(i) {
      do.call(ring_episode, c(list(agent, test[i, ], training = FALSE,
                                   epsilon = test_epsilon, temperature = test_temperature), settings))$result
    })
    testing[[model]] <- do.call(rbind, rows)
  }
  scores <- do.call(rbind, testing)
  summary <- do.call(rbind, lapply(testing, function(d) {
    entered <- !is.na(d$first_entry)
    data.frame(model = d$model[1], episodes = nrow(d), successes = sum(d$success),
               success_rate = mean(d$success), mean_steps = mean(d$steps),
               entry_rate = mean(entered),
               median_entry_if_entered = if (any(entered)) median(d$first_entry[entered]) else NA,
               mean_occupancy = mean(d$ring_occupancy),
               mean_unique_ring = mean(d$unique_ring_positions),
               mean_return = mean(d$total_return))
  }))
  list(agents = agents, training = do.call(rbind, training), testing = scores,
       summary = summary, test = test, settings = settings,
       train_epsilon = train_epsilon, test_epsilon = test_epsilon,
       train_temperature = train_temperature, test_temperature = test_temperature,
       train_stars = train_stars, test_stars = test_stars)
}

# Reproduce one frozen test episode, including every decision.
replay <- function(study, model = "Memory", episode = 1,
                   epsilon = study$test_epsilon, temperature = study$test_temperature) {
  stopifnot(model %in% names(study$agents), episode %in% study$test$episode)
  args <- list(study$agents[[model]], study$test[episode, ], trace = TRUE,
               epsilon = epsilon, temperature = temperature)
  do.call(ring_episode, c(args, study$settings))$path
}

# 5. Small deterministic checks ---------------------------------------------
ring_check <- function() {
  scene <- ring_scenarios(1)
  scene$heading <- 1
  a <- ring_agent("Memory")
  a$Q[, "Left"] <- 1
  z <- ring_episode(a, scene, trace = TRUE, epsilon = 0, max_steps = 5)
  stopifnot(identical(z$agent$Q, a$Q), z$result$total_return == -5,
            all(z$path$x == c(-1,-1,0,0,-1)), z$path$state_before[5] == 5,
            is.na(z$result$first_entry))
  scene$target_x <- -1
  scene$target_y <- 0
  scene$inner <- scene$outer <- 1
  z <- ring_episode(a, scene, training = TRUE, epsilon = 0, max_steps = 1)
  stopifnot(z$result$success, z$result$first_entry == 1, z$result$total_return == 100,
            abs(z$agent$Q[1,1] - 10.9) < 1e-8)
  TRUE
}

# 6. Compare decision rules without retraining -------------------------------
# All rows use the same frozen Q table and the same test scenarios.
compare_policies <- function(study, model = "Radius",
                             epsilons = c(0.1, 0.5, 1),
                             temperatures = c(1, 10, 100)) {
  stopifnot(model %in% names(study$agents), model != "Random")
  evaluate <- function(epsilon = 0, temperature = NULL) {
    rows <- lapply(seq_len(nrow(study$test)), function(i) {
      args <- list(agent = study$agents[[model]], scenario = study$test[i, ],
                   training = FALSE, epsilon = epsilon, temperature = temperature)
      do.call(ring_episode, c(args, study$settings))$result
    })
    d <- do.call(rbind, rows)
    label <- if (is.null(temperature)) paste("epsilon", epsilon) else paste("softmax", temperature)
    data.frame(policy = label, episodes = nrow(d), successes = sum(d$success),
               entry_rate = mean(!is.na(d$first_entry)),
               mean_unique_ring = mean(d$unique_ring_positions),
               mean_revisit = mean(d$revisit_rate))
  }
  results <- c(lapply(epsilons, evaluate),
               lapply(temperatures, function(t) evaluate(temperature = t)))
  do.call(rbind, results)
}
