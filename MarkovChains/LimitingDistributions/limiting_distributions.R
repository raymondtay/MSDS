## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(echo = TRUE, comment = "##", fig.width = 7, fig.height = 4)
options(digits = 6)
set.seed(2026)


## -----------------------------------------------------------------------------
states <- c("Sunny", "Cloudy", "Rainy")
P <- matrix(c(0.6, 0.3, 0.1,
              0.3, 0.4, 0.3,
              0.2, 0.3, 0.5),
            nrow = 3, byrow = TRUE, dimnames = list(states, states))
P


## -----------------------------------------------------------------------------
is_stochastic <- function(P, tol = 1e-12) {
  all(P >= 0) && all(abs(rowSums(P) - 1) < tol) && nrow(P) == ncol(P)
}
is_stochastic(P)


## -----------------------------------------------------------------------------
mat_pow <- function(P, n) {
  result <- diag(nrow(P)); dimnames(result) <- dimnames(P)
  base <- P
  while (n > 0) {
    if (n %% 2 == 1) result <- result %*% base
    base <- base %*% base
    n <- n %/% 2
  }
  result
}
for (n in c(1, 2, 5, 10, 20, 50)) {
  cat("\nP^", n, "\n", sep = ""); print(round(mat_pow(P, n), 6))
}


## -----------------------------------------------------------------------------
mu0 <- c(1, 0, 0)          # start Sunny for sure
mu0 %*% mat_pow(P, 50)


## -----------------------------------------------------------------------------
stationary_solve <- function(P) {
  k <- nrow(P)
  A <- t(P) - diag(k)
  A[k, ] <- 1                       # replace last equation with sum-to-one
  b <- c(rep(0, k - 1), 1)
  setNames(solve(A, b), rownames(P))
}
pi_lin <- stationary_solve(P)
pi_lin


## -----------------------------------------------------------------------------
stationary_eigen <- function(P) {
  e <- eigen(t(P))
  i <- which.min(abs(e$values - 1))
  v <- Re(e$vectors[, i])
  setNames(v / sum(v), rownames(P))
}
pi_eig <- stationary_eigen(P)
pi_eig
eigen(t(P))$values


## -----------------------------------------------------------------------------
simulate_chain <- function(P, n_steps, start = 1) {
  k <- nrow(P); x <- integer(n_steps); x[1] <- start
  cum <- t(apply(P, 1, cumsum))     # cumulative rows for fast sampling
  u <- runif(n_steps)
  for (t in 2:n_steps) x[t] <- findInterval(u[t], cum[x[t - 1], ]) + 1
  x
}
path <- simulate_chain(P, 200000, start = 3)
pi_sim <- setNames(tabulate(path, nbins = 3) / length(path), states)
pi_sim


## -----------------------------------------------------------------------------
cmp <- rbind(linear_system = pi_lin,
             eigenvector   = pi_eig,
             P_to_the_100  = mat_pow(P, 100)[1, ],
             simulation    = pi_sim)
round(cmp, 5)
max(abs(pi_lin - pi_eig))                 # exact methods agree to machine precision
max(abs(pi_lin %*% P - pi_lin))           # check pi P = pi


## -----------------------------------------------------------------------------
exact_pi <- c(7, 6, 5) / 18
max(abs(exact_pi - pi_lin))
max(abs(exact_pi %*% P - exact_pi))


## -----------------------------------------------------------------------------
is_irreducible <- function(P) {
  k <- nrow(P)
  A <- (P > 0) * 1
  R <- diag(k)
  for (i in seq_len(k - 1)) R <- ((R + R %*% A) > 0) * 1
  all(R > 0)
}
is_irreducible(P)


## -----------------------------------------------------------------------------
gcd <- function(a, b) if (b == 0) a else gcd(b, a %% b)
period <- function(P, i, max_n = 2 * nrow(P)^2) {
  A <- (P > 0) * 1; M <- diag(nrow(P)); g <- 0
  for (n in 1:max_n) {
    M <- ((M %*% A) > 0) * 1
    if (M[i, i] > 0) g <- gcd(g, n)
  }
  g
}
sapply(1:3, function(i) period(P, i))


## -----------------------------------------------------------------------------
is_regular <- function(P, max_r = (nrow(P) - 1)^2 + 1) {
  # Wielandt's bound: if P is primitive, P^r > 0 for r = (k-1)^2 + 1
  A <- (P > 0) * 1
  all(mat_pow(A, max_r) > 0)
}
is_regular(P)


## -----------------------------------------------------------------------------
tv_worst <- function(P, pi, n) {
  Pn <- mat_pow(P, n)
  max(apply(Pn, 1, function(row) 0.5 * sum(abs(row - pi))))
}
ns <- 0:30
d  <- sapply(ns, function(n) tv_worst(P, pi_lin, n))
lambda <- eigen(P)$values
lambda2 <- max(Mod(lambda[-1]))           # second-largest eigenvalue modulus (SLEM)
lambda2


## ----tvplot-------------------------------------------------------------------
plot(ns, d, log = "y", pch = 19, xlab = "n (steps)",
     ylab = "worst-case TV distance (log scale)",
     main = "Distance to stationarity vs. |lambda_2|^n")
lines(ns, d[2] / lambda2 * lambda2^ns, col = "red", lwd = 2)
legend("topright", c("TV distance", "slope = |lambda_2|^n"),
       pch = c(19, NA), lty = c(NA, 1), col = c("black", "red"), bty = "n")


## -----------------------------------------------------------------------------
ratios <- d[-1] / d[-length(d)]
round(ratios[10:15], 6)


## -----------------------------------------------------------------------------
which(d < 0.01)[1] - 1        # t_mix(0.01), subtract 1 because ns starts at 0
which(d < 0.25)[1] - 1        # t_mix(1/4), the conventional definition


## -----------------------------------------------------------------------------
return_times <- function(path, i) diff(which(path == i))
m_sim   <- sapply(1:3, function(i) mean(return_times(path, i)))
m_exact <- 1 / pi_lin
round(rbind(simulated = m_sim, exact_1_over_pi = m_exact), 4)


## ----ergodic------------------------------------------------------------------
f <- c(10, 4, 0)
running_avg <- cumsum(f[path]) / seq_along(path)
exact <- sum(pi_lin * f)
exact
running_avg[c(100, 1000, 10000, 100000, 200000)]
plot(running_avg[1:20000], type = "l", log = "x", ylim = c(3, 8),
     xlab = "n (log scale)", ylab = "running average of f(X_t)",
     main = "Ergodic theorem: time average -> sum(pi * f)")
abline(h = exact, col = "red", lwd = 2)


## -----------------------------------------------------------------------------
Pflip <- matrix(c(0, 1,
                  1, 0), 2, byrow = TRUE, dimnames = list(c("A","B"), c("A","B")))
is_irreducible(Pflip); period(Pflip, 1)
stationary_solve(Pflip)        # a stationary distribution exists ...
mat_pow(Pflip, 100); mat_pow(Pflip, 101)   # ... but P^n never settles
eigen(Pflip)$values            # second eigenvalue has modulus 1: no geometric decay


## -----------------------------------------------------------------------------
cesaro <- function(P, n) Reduce(`+`, lapply(0:(n - 1), function(t) mat_pow(P, t))) / n
cesaro(Pflip, 1001)


## -----------------------------------------------------------------------------
Pcyc <- matrix(0, 4, 4)
for (i in 1:4) { Pcyc[i, i %% 4 + 1] <- 0.5; Pcyc[i, (i - 2) %% 4 + 1] <- 0.5 }
Pcyc
period(Pcyc, 1)
mat_pow(Pcyc, 50)[1, ]; mat_pow(Pcyc, 51)[1, ]


## -----------------------------------------------------------------------------
Plazy <- 0.5 * (diag(4) + Pcyc)
period(Plazy, 1)
round(mat_pow(Plazy, 50), 6)


## -----------------------------------------------------------------------------
Pred <- matrix(c(0.5, 0.5, 0.0, 0.0, 0.0,
                 0.3, 0.7, 0.0, 0.0, 0.0,
                 0.2, 0.1, 0.4, 0.2, 0.1,
                 0.0, 0.0, 0.0, 0.6, 0.4,
                 0.0, 0.0, 0.0, 0.1, 0.9), 5, byrow = TRUE)
is_stochastic(Pred); is_irreducible(Pred)
round(mat_pow(Pred, 200), 6)


## -----------------------------------------------------------------------------
round(eigen(t(Pred))$values, 6)


## -----------------------------------------------------------------------------
Q <- Pred[3, 3, drop = FALSE]
R <- Pred[3, c(1, 2, 4, 5), drop = FALSE]
N <- solve(diag(1) - Q)
B <- N %*% R
c(into_class_12 = sum(B[1, 1:2]), into_class_45 = sum(B[1, 3:4]))
# compare with the limit: class weight times that class's stationary distribution
pi12 <- stationary_solve(Pred[1:2, 1:2]); pi45 <- stationary_solve(Pred[4:5, 4:5])
predicted_row3 <- c(sum(B[1, 1:2]) * pi12, 0, sum(B[1, 3:4]) * pi45)
round(rbind(predicted = predicted_row3, P_200_row3 = mat_pow(Pred, 200)[3, ]), 6)


## -----------------------------------------------------------------------------
p <- 0.4; S <- 0:4
Pgr <- matrix(0, 5, 5, dimnames = list(S, S))
Pgr[1, 1] <- 1; Pgr[5, 5] <- 1
for (i in 2:4) { Pgr[i, i + 1] <- p; Pgr[i, i - 1] <- 1 - p }
round(mat_pow(Pgr, 500), 6)


## -----------------------------------------------------------------------------
q <- 1 - p; i <- 1:3
closed_form <- (1 - (q / p)^i) / (1 - (q / p)^4)
trans <- 2:4; absb <- c(1, 5)
Ngr <- solve(diag(3) - Pgr[trans, trans])
Bgr <- Ngr %*% Pgr[trans, absb]
round(cbind(closed_form, B_matrix = Bgr[, 2], P_500 = mat_pow(Pgr, 500)[trans, 5]), 8)
rowSums(Ngr)   # expected number of steps before absorption from 1, 2, 3 dollars


## -----------------------------------------------------------------------------
analyze_chain <- function(P) {
  stopifnot(is_stochastic(P))
  irr <- is_irreducible(P)
  per <- if (irr) period(P, 1) else NA
  out <- list(irreducible = irr, period = per,
              regular = is_regular(P),
              eigenvalue_moduli = round(sort(Mod(eigen(P)$values), decreasing = TRUE), 6))
  if (irr) out$stationary <- round(stationary_solve(P), 6)
  out$verdict <- if (out$regular) "Unique limiting distribution = stationary distribution"
    else if (irr) "Unique stationary distribution, but no limit (periodic); use Cesaro averages"
    else "Reducible: limit (if any) depends on the start; analyse classes separately"
  out
}
analyze_chain(P)$verdict
analyze_chain(Pcyc)$verdict
analyze_chain(Pred)$verdict
str(analyze_chain(P))


## -----------------------------------------------------------------------------
sessionInfo()$R.version$version.string

