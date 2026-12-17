set.seed(20260523)

cron_alpha_cov <- function(S) {
  V <- cov(S, use = "everything")
  K <- ncol(V)
  K / (K - 1) * (1 - sum(diag(V)) / sum(V))
}

build_quad <- function(S, score_min = 0, score_max = 6) {
  S_shift <- as.matrix(S - score_min)
  N <- nrow(S_shift)
  K <- ncol(S_shift)
  miss <- which(is.na(S_shift), arr.ind = TRUE)
  C <- nrow(miss)
  S0 <- S_shift
  S0[is.na(S0)] <- 0
  colsum <- colSums(S0)
  rowsum <- rowSums(S0)
  total <- sum(rowsum)

  Ax <- matrix(0, C, C)
  bx <- numeric(C)
  Ay <- matrix(0, C, C)
  by <- numeric(C)

  if (C > 0) {
    diag_coef <- (1 - 1 / N) / (N - 1)
    same_off <- -2 / (N * (N - 1))
    for (p in seq_len(C)) {
      ip <- miss[p, 1]
      jp <- miss[p, 2]
      Ax[p, p] <- 2 * diag_coef
      bx[p] <- -2 * colsum[jp] / (N * (N - 1))
      Ay[p, p] <- 2 * diag_coef
      by[p] <- 2 * (rowsum[ip] - total / N) / (N - 1)
    }
    if (C > 1) {
      for (p in seq_len(C - 1)) {
        for (q in (p + 1):C) {
          ip <- miss[p, 1]
          jp <- miss[p, 2]
          iq <- miss[q, 1]
          jq <- miss[q, 2]
          if (jp == jq) Ax[p, q] <- Ax[q, p] <- same_off
          if (ip == iq) {
            Ay[p, q] <- Ay[q, p] <- 2 * (1 - 1 / N) / (N - 1)
          } else {
            Ay[p, q] <- Ay[q, p] <- same_off
          }
        }
      }
    }
  }

  cx <- sum(apply(S0, 2, function(z) sum(z^2) - sum(z)^2 / N)) / (N - 1)
  cy <- (sum(rowsum^2) - total^2 / N) / (N - 1)
  list(
    S_shift = S_shift, N = N, K = K, miss = miss, C = C,
    Ax = Ax, bx = bx, cx = cx, Ay = Ay, by = by, cy = cy,
    score_max_shift = score_max - score_min
  )
}

alpha_from_x <- function(x, quad) {
  if (quad$C == 0) return(cron_alpha_cov(quad$S_shift))
  sx <- 0.5 * drop(t(x) %*% quad$Ax %*% x) + sum(quad$bx * x) + quad$cx
  sy <- 0.5 * drop(t(x) %*% quad$Ay %*% x) + sum(quad$by * x) + quad$cy
  quad$K / (quad$K - 1) * (1 - sx / sy)
}

grad_alpha <- function(x, quad) {
  sx <- 0.5 * drop(t(x) %*% quad$Ax %*% x) + sum(quad$bx * x) + quad$cx
  sy <- 0.5 * drop(t(x) %*% quad$Ay %*% x) + sum(quad$by * x) + quad$cy
  gsx <- drop(quad$Ax %*% x) + quad$bx
  gsy <- drop(quad$Ay %*% x) + quad$by
  -(quad$K / (quad$K - 1)) * (gsx * sy - sx * gsy) / (sy^2)
}

opt_lower <- function(quad, n_starts = 6, maxit = 600) {
  C <- quad$C
  M <- quad$score_max_shift
  if (C == 0) return(list(value = alpha_from_x(numeric(0), quad), convergence = 0))

  starts <- list(rep(0, C), rep(M, C), rep(M / 2, C))
  for (s in seq_len(n_starts)) {
    starts[[length(starts) + 1]] <- sample(0:M, C, replace = TRUE)
  }

  best_value <- Inf
  best_convergence <- NA_integer_
  for (st in starts) {
    fit <- optim(
      st,
      fn = function(x) alpha_from_x(x, quad),
      gr = function(x) grad_alpha(x, quad),
      method = "L-BFGS-B",
      lower = rep(0, C),
      upper = rep(M, C),
      control = list(maxit = maxit, factr = 1e6)
    )
    if (fit$value < best_value) {
      best_value <- fit$value
      best_convergence <- fit$convergence
    }
  }
  list(value = best_value, convergence = best_convergence)
}

generate_complete <- function(N, K, L, alpha_true) {
  rho <- alpha_true / (K - alpha_true * (K - 1))
  lambda <- sqrt(rho)
  sigma_e <- sqrt(1 - rho)
  theta <- rnorm(N)
  Y <- lambda * theta + matrix(rnorm(N * K, sd = sigma_e), nrow = N, ncol = K)
  S <- apply(Y, 2, function(y) {
    cuts <- quantile(y, probs = seq(1 / L, (L - 1) / L, by = 1 / L), type = 8)
    as.integer(cut(y, breaks = c(-Inf, cuts, Inf), labels = FALSE)) - 1L
  })
  colnames(S) <- paste0("I", seq_len(K))
  S
}

make_missing <- function(S, mechanism, p_miss) {
  N <- nrow(S)
  K <- ncol(S)
  C <- max(1L, round(p_miss * N * K))

  if (mechanism == "MCAR") {
    w <- matrix(1, N, K)
  } else if (mechanism == "MAR-covariate") {
    z <- rbinom(N, 1, .5)
    w <- matrix(ifelse(z == 1, 2, 1), N, K)
  } else if (mechanism == "MAR-correlation") {
    R <- suppressWarnings(cor(S))
    R[!is.finite(R)] <- 0
    rbar <- rowMeans(abs(R - diag(ncol(R))))
    if (!is.finite(mean(rbar)) || mean(rbar) <= 0) rbar <- rep(1, K)
    w <- matrix(rbar / mean(rbar), N, K, byrow = TRUE)
  } else if (mechanism == "MNAR-tail") {
    Tscore <- rowSums(S)
    d <- abs(Tscore - median(Tscore))
    denom <- mean(d)
    if (!is.finite(denom) || denom <= 0) d <- rep(0, N)
    w <- matrix(1 + d / max(mean(d), .Machine$double.eps), N, K)
  } else {
    stop("Unknown missingness mechanism: ", mechanism)
  }

  cells <- sample(seq_len(N * K), size = C, replace = FALSE, prob = as.vector(w))
  S_missing <- S
  S_missing[cells] <- NA
  S_missing
}

run_one <- function(task) {
  set.seed(task$seed)
  S <- generate_complete(task$N, task$K, task$L, task$alpha_true)
  complete_alpha <- cron_alpha_cov(S)
  S_missing <- make_missing(S, task$mechanism, task$p_miss)
  quad <- build_quad(S_missing, score_min = 0, score_max = task$L - 1)
  opt <- opt_lower(quad, n_starts = task$n_starts)
  data.frame(
    alpha_true = task$alpha_true,
    p_miss = task$p_miss,
    N = task$N,
    K = task$K,
    L = task$L,
    mechanism = task$mechanism,
    rep = task$rep,
    missing_entries = quad$C,
    complete_alpha = complete_alpha,
    lower_bound = opt$value,
    convergence = opt$convergence,
    seed = task$seed
  )
}

design <- expand.grid(
  alpha_true = c(.80, .85, .90, .95),
  p_miss = c(.005, .01, .02, .03, .05),
  N = c(100, 300),
  K = c(4, 6, 8),
  L = c(5, 7),
  mechanism = c("MCAR", "MAR-covariate", "MAR-correlation", "MNAR-tail"),
  rep = seq_len(10),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
design$seed <- 20260523 + seq_len(nrow(design))
design$n_starts <- 30L

message("Expanded simulation tasks: ", nrow(design))
message("Design conditions: ", nrow(unique(design[c("alpha_true", "p_miss", "N", "K", "L", "mechanism")])))

cores <- min(6L, max(1L, parallel::detectCores(logical = TRUE) - 1L))
message("Using cores: ", cores)

tasks <- split(design, seq_len(nrow(design)))
started <- Sys.time()
if (cores > 1L) {
  replications <- parallel::mclapply(tasks, function(d) run_one(as.list(d[1, ])), mc.cores = cores)
} else {
  replications <- lapply(tasks, function(d) run_one(as.list(d[1, ])))
}
elapsed <- difftime(Sys.time(), started, units = "mins")
message("Elapsed minutes: ", round(as.numeric(elapsed), 2))

replications <- do.call(rbind, replications)
write.csv(replications, "simulation_expanded_replications.csv", row.names = FALSE)

group_vars <- c("alpha_true", "p_miss", "N", "K", "L", "mechanism")

group_key <- interaction(replications[group_vars], drop = TRUE, sep = "|")
group_indices <- split(seq_len(nrow(replications)), group_key)
condition_summary <- do.call(
  rbind,
  lapply(group_indices, function(idx) {
    first <- replications[idx[1], group_vars, drop = FALSE]
    data.frame(
      first,
      lower_bound_mean = mean(replications$lower_bound[idx]),
      lower_bound_sd = sd(replications$lower_bound[idx]),
      lower_bound_min = min(replications$lower_bound[idx]),
      lower_bound_max = max(replications$lower_bound[idx]),
      complete_alpha_mean = mean(replications$complete_alpha[idx]),
      complete_alpha_sd = sd(replications$complete_alpha[idx]),
      complete_alpha_min = min(replications$complete_alpha[idx]),
      complete_alpha_max = max(replications$complete_alpha[idx]),
      missing_entries_mean = mean(replications$missing_entries[idx]),
      missing_entries_sd = sd(replications$missing_entries[idx]),
      missing_entries_min = min(replications$missing_entries[idx]),
      missing_entries_max = max(replications$missing_entries[idx])
    )
  })
)
rownames(condition_summary) <- NULL
condition_summary$guarantee_80 <- condition_summary$lower_bound_mean >= .80

success <- subset(condition_summary, guarantee_80)
success <- success[order(-success$lower_bound_mean), ]

heatmap_counts <- aggregate(
  guarantee_80 ~ alpha_true + p_miss,
  data = condition_summary,
  FUN = sum
)

factor_counts <- do.call(
  rbind,
  list(
    data.frame(feature = "True reliability", level = as.character(sort(unique(condition_summary$alpha_true))),
               successful_conditions = as.integer(table(factor(subset(condition_summary, guarantee_80)$alpha_true,
                                                                levels = sort(unique(condition_summary$alpha_true)))))),
    data.frame(feature = "Missing proportion", level = as.character(sort(unique(condition_summary$p_miss))),
               successful_conditions = as.integer(table(factor(subset(condition_summary, guarantee_80)$p_miss,
                                                                levels = sort(unique(condition_summary$p_miss)))))),
    data.frame(feature = "Sample size", level = as.character(sort(unique(condition_summary$N))),
               successful_conditions = as.integer(table(factor(subset(condition_summary, guarantee_80)$N,
                                                                levels = sort(unique(condition_summary$N)))))),
    data.frame(feature = "Items", level = as.character(sort(unique(condition_summary$K))),
               successful_conditions = as.integer(table(factor(subset(condition_summary, guarantee_80)$K,
                                                                levels = sort(unique(condition_summary$K)))))),
    data.frame(feature = "Response categories", level = as.character(sort(unique(condition_summary$L))),
               successful_conditions = as.integer(table(factor(subset(condition_summary, guarantee_80)$L,
                                                                levels = sort(unique(condition_summary$L)))))),
    data.frame(feature = "Mechanism", level = sort(unique(condition_summary$mechanism)),
               successful_conditions = as.integer(table(factor(subset(condition_summary, guarantee_80)$mechanism,
                                                                levels = sort(unique(condition_summary$mechanism))))))
  )
)

write.csv(replications, "simulation_expanded_replications.csv", row.names = FALSE)
write.csv(condition_summary, "simulation_expanded_condition_summary.csv", row.names = FALSE)
write.csv(success, "simulation_expanded_success_conditions.csv", row.names = FALSE)
write.csv(heatmap_counts, "simulation_expanded_heatmap_counts.csv", row.names = FALSE)
write.csv(factor_counts, "simulation_expanded_factor_counts.csv", row.names = FALSE)

print(head(success, 20))
print(heatmap_counts)
print(factor_counts)
