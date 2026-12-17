library(psych)
library(mice)

set.seed(20260522)

cron_alpha_cov <- function(S) {
  V <- cov(S, use = "everything")
  K <- ncol(V)
  K / (K - 1) * (1 - sum(diag(V)) / sum(V))
}

cron_alpha_pairwise <- function(S) {
  V <- cov(S, use = "pairwise.complete.obs")
  K <- ncol(V)
  K / (K - 1) * (1 - sum(diag(V)) / sum(V))
}

build_quad <- function(S, score_min = 1, score_max = 6) {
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

  diag_coef <- (1 - 1 / N) / (N - 1)
  same_off <- -2 / (N * (N - 1))
  for (p in seq_len(C)) {
    ip <- miss[p, 1]; jp <- miss[p, 2]
    Ax[p, p] <- 2 * diag_coef
    bx[p] <- -2 * colsum[jp] / (N * (N - 1))
    Ay[p, p] <- 2 * diag_coef
    by[p] <- 2 * (rowsum[ip] - total / N) / (N - 1)
  }
  if (C > 1) {
    for (p in seq_len(C - 1)) {
      for (q in (p + 1):C) {
        ip <- miss[p, 1]; jp <- miss[p, 2]
        iq <- miss[q, 1]; jq <- miss[q, 2]
        if (jp == jq) Ax[p, q] <- Ax[q, p] <- same_off
        if (ip == iq) {
          Ay[p, q] <- Ay[q, p] <- 2 * (1 - 1 / N) / (N - 1)
        } else {
          Ay[p, q] <- Ay[q, p] <- same_off
        }
      }
    }
  }
  cx <- sum(apply(S0, 2, function(z) sum(z^2) - sum(z)^2 / N)) / (N - 1)
  cy <- (sum(rowsum^2) - total^2 / N) / (N - 1)
  list(S_shift = S_shift, N = N, K = K, miss = miss, C = C,
       Ax = Ax, bx = bx, cx = cx, Ay = Ay, by = by, cy = cy,
       score_max_shift = score_max - score_min)
}

alpha_from_x <- function(x, quad) {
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

opt_bound <- function(quad, n_starts = 60) {
  C <- quad$C
  M <- quad$score_max_shift
  starts <- list(rep(0, C), rep(M, C), rep(M / 2, C))
  for (s in seq_len(n_starts)) starts[[length(starts) + 1]] <- sample(0:M, C, replace = TRUE)

  best_min <- list(value = Inf, par = NULL)
  best_max <- list(value = -Inf, par = NULL)
  for (st in starts) {
    mn <- optim(st, fn = function(x) alpha_from_x(x, quad),
                gr = function(x) grad_alpha(x, quad),
                method = "L-BFGS-B", lower = rep(0, C), upper = rep(M, C),
                control = list(maxit = 1000, factr = 1e5))
    if (mn$value < best_min$value) best_min <- list(value = mn$value, par = mn$par)
    mx <- optim(st, fn = function(x) -alpha_from_x(x, quad),
                gr = function(x) -grad_alpha(x, quad),
                method = "L-BFGS-B", lower = rep(0, C), upper = rep(M, C),
                control = list(maxit = 1000, factr = 1e5))
    val <- -mx$value
    if (val > best_max$value) best_max <- list(value = val, par = mx$par)
  }
  list(min = best_min, max = best_max)
}

rough_bound <- function(quad, n = 5000) {
  C <- quad$C
  M <- quad$score_max_shift
  vals <- numeric(n + 3)
  vals[1] <- alpha_from_x(rep(0, C), quad)
  vals[2] <- alpha_from_x(rep(M, C), quad)
  vals[3] <- alpha_from_x(rep(M / 2, C), quad)
  for (i in seq_len(n)) {
    vals[i + 3] <- alpha_from_x(sample(0:M, C, replace = TRUE), quad)
  }
  range(vals)
}

data(bfi, package = "psych")
items <- paste0("N", 1:5)
S <- as.data.frame(bfi[, items])

listwise_alpha <- cron_alpha_cov(na.omit(S))
pairwise_alpha <- cron_alpha_pairwise(S)

item_mean <- S
for (j in names(item_mean)) item_mean[[j]][is.na(item_mean[[j]])] <- mean(item_mean[[j]], na.rm = TRUE)
item_mean_alpha <- cron_alpha_cov(item_mean)

person_mean <- S
for (i in seq_len(nrow(person_mean))) {
  if (anyNA(person_mean[i, ])) {
    m <- mean(as.numeric(person_mean[i, ]), na.rm = TRUE)
    person_mean[i, is.na(person_mean[i, ])] <- m
  }
}
person_mean_alpha <- cron_alpha_cov(person_mean)

imp <- mice(S, m = 20, maxit = 20, printFlag = FALSE, method = "pmm", seed = 20260522)
mi_alphas <- sapply(seq_len(20), function(i) cron_alpha_cov(complete(imp, i)))

quad <- build_quad(S, score_min = 1, score_max = 6)

# validation: the quadratic alpha equals direct alpha after item-mean completion
x_item_mean <- numeric(quad$C)
for (p in seq_len(quad$C)) {
  j <- quad$miss[p, 2]
  x_item_mean[p] <- mean(S[[j]], na.rm = TRUE) - 1
}
quad_item_alpha <- alpha_from_x(x_item_mean, quad)

rough <- rough_bound(quad, n = 5000)
opt <- opt_bound(quad, n_starts = 80)

# The empirical illustration reports the continuous endpoints.
stopifnot(abs(quad_item_alpha - item_mean_alpha) < 1e-10)
for (solution in list(opt$min, opt$max)) {
  completed <- as.matrix(S)
  completed[quad$miss] <- solution$par + 1
  stopifnot(abs(cron_alpha_cov(completed) - solution$value) < 1e-9)
}
comparison <- data.frame(
  Method = c("Listwise deletion", "Pairwise covariance", "Item-mean imputation",
             "Person-mean imputation", "Multiple imputation (PMM)",
             "Continuous minimum", "Continuous maximum"),
  Alpha = c(listwise_alpha, pairwise_alpha, item_mean_alpha, person_mean_alpha,
            mean(mi_alphas), opt$min$value, opt$max$value)
)
print(comparison, digits = 10)
print(c(N = nrow(S), K = ncol(S), complete_cases = sum(complete.cases(S)),
        missing_entries = sum(is.na(S)), incomplete_cases = sum(!complete.cases(S))))
print(c(mi_sd = sd(mi_alphas), diagnostic_min = rough[1], diagnostic_max = rough[2]))
write.csv(comparison, "bfi_neuroticism_alpha_comparison.csv", row.names = FALSE)
