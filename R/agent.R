#' Build a small world contact network
#'
#' Creates a Watts-Strogatz small world network as an edge list. Each
#' node connects to its nearest neighbors on a ring. Each edge rewires
#' with probability `p`. With `p = 0` the network is a regular ring
#' where every node has degree `k`.
#'
#' @param n Number of nodes.
#' @param k Degree of each node. Must be even and smaller than `n`.
#' @param p Rewiring probability between 0 and 1.
#'
#' @return A data frame with `from` and `to` columns. Each edge appears
#'   once with the lower node id first.
#' @seealso [run_agent_model()]
#' @export
#' @examples
#' edges <- watts_strogatz(n = 20, k = 4, p = 0.1)
#' head(edges)
watts_strogatz <- function(n = 100, k = 6, p = 0.05) {
  assert_number(n, lower = 2)
  assert_number(k, lower = 2)
  assert_number(p, lower = 0, upper = 1)
  if (k %% 2 != 0) {
    stop("k must be even.")
  }
  if (k >= n) {
    stop("k must be smaller than n.")
  }

  half <- k / 2
  pairs <- matrix(0, nrow = n * k, ncol = 2)
  index <- 0L
  for (i in seq_len(n)) {
    for (j in seq_len(half)) {
      forward <- ((i - 1 + j) %% n) + 1
      backward <- ((i - 1 - j) %% n) + 1
      index <- index + 1L
      pairs[index, ] <- sort(c(i, forward))
      index <- index + 1L
      pairs[index, ] <- sort(c(i, backward))
    }
  }
  pairs <- unique(pairs)

  if (p > 0) {
    neighbours <- neighbor_lists(pairs, n)
    for (i in seq_len(nrow(pairs))) {
      if (runif(1) < p) {
        a <- pairs[i, 1]
        b <- pairs[i, 2]
        current <- neighbours[[a]]
        if (length(current) >= n - 1) {
          next
        }
        repeat {
          candidate <- sample.int(n, 1)
          if (candidate != a && candidate != b && !(candidate %in% current)) {
            break
          }
        }
        pairs[i, 2] <- candidate
        current <- sort(c(current, candidate))
        neighbours[[a]] <- current
      }
    }
  }

  pairs <- unique(t(apply(pairs, 1, sort)))
  data.frame(from = pairs[, 1], to = pairs[, 2])
}

neighbor_lists <- function(edges, n) {
  adjacency <- vector("list", n)
  for (i in seq_len(nrow(edges))) {
    a <- edges[i, 1]
    b <- edges[i, 2]
    adjacency[[a]] <- c(adjacency[[a]], b)
    adjacency[[b]] <- c(adjacency[[b]], a)
  }
  lapply(adjacency, sort)
}

#' Run the agent based model
#'
#' Simulates an outbreak with a small agent based model on a contact
#' network. Each agent has one of four states: susceptible, exposed,
#' infectious, or recovered. Exposed agents become infectious after
#' the latent period. Infectious agents recover after the infectious
#' period.
#'
#' The model advances in daily steps. On each day, every infectious
#' agent infects each susceptible neighbor with probability
#' `transmission_prob`. The model is deterministic for a given seed.
#'
#' @param params Parameter set from [agent_params()].
#'
#' @return A `contagion_sim` object with the run data and parameters.
#'   The data frame has one row per day with these columns: `time`,
#'   `susceptible`, `exposed`, `infectious`, `recovered`,
#'   `cumulative_cases`, and `cases`. The `cases` column is the daily
#'   incidence.
#' @seealso [agent_params()], [watts_strogatz()], [run_comparison()]
#' @export
#' @examples
#' result <- run_agent_model(agent_params(duration = 60, seed = 7))
#' head(result$data)
run_agent_model <- function(params = agent_params()) {
  p <- params
  set.seed(p$seed)
  N <- p$N
  edges <- p$edges
  if (is.null(edges)) {
    edges <- watts_strogatz(N, p$degree, p$rewire_prob)
  }
  adjacency <- neighbor_lists(as.matrix(edges[, c("from", "to")]), N)

  state <- rep("S", N)
  latent_left <- integer(N)
  infectious_left <- integer(N)

  seed_count <- p$init_exposed + p$init_infectious
  if (seed_count > 0) {
    seeded <- sample.int(N, seed_count)
    if (p$init_exposed > 0) {
      exposed_ids <- seeded[seq_len(p$init_exposed)]
      state[exposed_ids] <- "E"
      latent_left[exposed_ids] <- p$latent_days
    }
    if (p$init_infectious > 0) {
      infectious_ids <- seeded[p$init_exposed + seq_len(p$init_infectious)]
      state[infectious_ids] <- "I"
      infectious_left[infectious_ids] <- p$infectious_days
    }
  }

  # Vaccination runs once at its scheduled time.
  run_vaccination <- function(state, coverage, efficacy) {
    susceptible_ids <- which(state == "S")
    move <- min(length(susceptible_ids), round(N * coverage * efficacy))
    if (move > 0) {
      recipients <- sample(susceptible_ids, move)
      state[recipients] <- "R"
    }
    state
  }

  for (intervention in p$interventions) {
    if (intervention$type == "vaccination" && intervention$time == 0) {
      state <- run_vaccination(state, intervention$coverage, intervention$efficacy)
    }
  }

  records <- vector("list", p$duration + 1L)
  record_counts <- function(state) {
    c(
      susceptible = sum(state == "S"),
      exposed = sum(state == "E"),
      infectious = sum(state == "I"),
      recovered = sum(state == "R")
    )
  }

  start_counts <- record_counts(state)
  records[[1L]] <- c(start_counts, cases = 0)

  for (day in seq_len(p$duration)) {
    for (intervention in p$interventions) {
      if (intervention$type == "vaccination" && intervention$time == day) {
        state <- run_vaccination(state, intervention$coverage, intervention$efficacy)
      }
    }

    dist_factor <- transmission_factor(day, p)
    newly_exposed <- integer(0)
    infectious_ids <- which(state == "I")
    if (length(infectious_ids) > 0 && dist_factor > 0) {
      prob <- p$transmission_prob * dist_factor
      for (infectious_id in infectious_ids) {
        neighbours <- adjacency[[infectious_id]]
        susceptible_neighbours <- neighbours[state[neighbours] == "S"]
        if (length(susceptible_neighbours) > 0) {
          hits <- susceptible_neighbours[runif(length(susceptible_neighbours)) < prob]
          newly_exposed <- c(newly_exposed, hits)
        }
      }
      newly_exposed <- unique(newly_exposed)
    }

    exposed_ids <- which(state == "E")
    latent_left[exposed_ids] <- latent_left[exposed_ids] - 1L
    become_infectious <- exposed_ids[latent_left[exposed_ids] <= 0L]
    if (length(become_infectious) > 0) {
      state[become_infectious] <- "I"
      infectious_left[become_infectious] <- p$infectious_days
    }

    infectious_ids <- which(state == "I")
    infectious_left[infectious_ids] <- infectious_left[infectious_ids] - 1L
    recover <- infectious_ids[infectious_left[infectious_ids] <= 0L]
    if (length(recover) > 0) {
      state[recover] <- "R"
    }

    if (length(newly_exposed) > 0) {
      state[newly_exposed] <- "E"
      latent_left[newly_exposed] <- p$latent_days
    }

    counts <- record_counts(state)
    records[[day + 1L]] <- c(counts, cases = length(newly_exposed))
  }

  m <- do.call(rbind, records)
  df <- data.frame(
    time = seq.int(0L, p$duration),
    susceptible = m[, "susceptible"],
    exposed = m[, "exposed"],
    infectious = m[, "infectious"],
    recovered = m[, "recovered"]
  )
  df$cases <- m[, "cases"]
  df$cumulative_cases <- seed_count + cumsum(df$cases)

  structure(
    list(data = df, params = p, model = "agent"),
    class = c("contagion_sim", "list")
  )
}

transmission_factor <- function(day, params) {
  factor <- 1
  if (!is.null(params$interventions)) {
    for (intervention in params$interventions) {
      if (intervention$type == "distancing" && day >= intervention$time) {
        factor <- factor * (1 - intervention$effect)
      }
    }
  }
  factor
}
