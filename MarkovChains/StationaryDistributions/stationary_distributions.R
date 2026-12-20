## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(echo = TRUE, comment = "##", fig.width = 7, fig.height = 4)
options(digits = 6)
set.seed(2026)


## -----------------------------------------------------------------------------
brands <- c("A", "B", "C", "D")
P <- matrix(c(0.7, 0.1, 0.1, 0.1,
              0.2, 0.6, 0.1, 0.1,
              0.1, 0.2, 0.5, 0.2,
              0.1, 0.1, 0.3, 0.5),
            nrow = 4, byrow = TRUE, dimnames = list(brands, brands))
P
is_stochastic <- function(P, tol = 1e-12)
  nrow(P) == ncol(P) && all(P >= 0) && all(abs(rowSums(P) - 1) < tol)
is_stochastic(P)


## -----------------------------------------------------------------------------
stationary_solve <- function(P) {
  k <- nrow(P)
  A <- t(P) - diag(k)
  A[k, ] <- 1
  setNames(solve(A, c(rep(0, k - 1), 1)), rownames(P))
}
pi_P <- stationary_solve(P)
pi_P
sum(pi_P)
max(abs(pi_P %*% P - pi_P))     # residual of pi P = pi


## -----------------------------------------------------------------------------
step_many <- function(x, P) {               # advance a vector of states by one step
  cum <- t(apply(P, 1, cumsum)); u <- runif(length(x))
  rowSums(u > cum[x, , drop = FALSE]) + 1   # index of first cumulative prob >= u
}
n_cust <- 1e5
x_pi <- sample(1:4, n_cust, replace = TRUE, prob = pi_P)
x_A  <- rep(1L, n_cust)
share_pi <- share_A <- matrix(NA, 11, 4, dimnames = list(paste0("month", 0:10), brands))
for (m in 0:10) {
  share_pi[m + 1, ] <- tabulate(x_pi, 4) / n_cust
  share_A[m + 1, ]  <- tabulate(x_A, 4) / n_cust
  x_pi <- step_many(x_pi, P); x_A <- step_many(x_A, P)
}
round(share_pi, 4)
round(share_A, 4)


## -----------------------------------------------------------------------------
Fl <- diag(pi_P) %*% P; dimnames(Fl) <- dimnames(P)
round(Fl, 5)
flow_in  <- colSums(Fl) - diag(Fl)
flow_out <- rowSums(Fl) - diag(Fl)
round(rbind(flow_in, flow_out, difference = flow_in - flow_out), 12)


## -----------------------------------------------------------------------------
stationary_eigen <- function(P) {
  e <- eigen(t(P)); i <- which.min(abs(e$values - 1))
  v <- Re(e$vectors[, i]); setNames(v / sum(v), rownames(P))
}
stationary_eigen(P)
round(eigen(t(P))$values, 6)


## -----------------------------------------------------------------------------
stationary_svd <- function(P, tol = 1e-10) {
  s <- svd(t(P) - diag(nrow(P)))
  null <- s$v[, s$d < tol * max(s$d), drop = FALSE]
  if (ncol(null) != 1) warning("null space has dimension ", ncol(null))
  v <- null[, 1]; setNames(v / sum(v), rownames(P))
}
stationary_svd(P)
svd(t(P) - diag(4))$d            # exactly one (numerically) zero singular value


## -----------------------------------------------------------------------------
stationary_power <- function(P, tol = 1e-14, max_iter = 1e5) {
  mu <- rep(1 / nrow(P), nrow(P))
  for (it in 1:max_iter) {
    new <- drop(mu %*% P)
    if (sum(abs(new - mu)) < tol) break
    mu <- new
  }
  structure(setNames(new, rownames(P)), iterations = it)
}
pw <- stationary_power(P)
pw


## -----------------------------------------------------------------------------
stationary_cofactor <- function(P) {
  M <- diag(nrow(P)) - P
  d <- sapply(seq_len(nrow(P)), function(i) det(M[-i, -i, drop = FALSE]))
  setNames(d / sum(d), rownames(P))
}
stationary_cofactor(P)
M10 <- round(10 * (diag(4) - P))                     # integer matrix
cof <- round(sapply(1:4, function(i) det(M10[-i, -i])))
gcd <- function(a, b) if (b == 0) a else gcd(b, a %% b)
g <- Reduce(gcd, cof)
cat("pi = (", paste(cof / g, collapse = ", "), ") /", sum(cof) / g, "\n")
exact <- (cof / g) / (sum(cof) / g)
max(abs(exact - pi_P))


## -----------------------------------------------------------------------------
stationary_gth <- function(P) {
  k <- nrow(P); A <- unname(P)
  for (n in k:2) {                                   # eliminate state n
    s <- sum(A[n, 1:(n - 1)])                        # = 1 - A[n,n], but computed without subtraction
    A[1:(n - 1), n] <- A[1:(n - 1), n] / s
    A[1:(n - 1), 1:(n - 1)] <- A[1:(n - 1), 1:(n - 1)] +
      A[1:(n - 1), n, drop = FALSE] %*% A[n, 1:(n - 1), drop = FALSE]
  }
  x <- numeric(k); x[1] <- 1                         # back-substitution
  for (j in 2:k) x[j] <- sum(x[1:(j - 1)] * A[1:(j - 1), j])
  setNames(x / sum(x), rownames(P))
}
stationary_gth(P)


## -----------------------------------------------------------------------------
cmp <- rbind(A_linear = stationary_solve(P), B_eigen = stationary_eigen(P),
             C_svd = stationary_svd(P), D_power = pw,
             E_cofactor = stationary_cofactor(P), F_gth = stationary_gth(P))
cbind(round(cmp, 8), max_abs_error_vs_exact = apply(cmp, 1, function(r) max(abs(r - exact))))
attr(pw, "iterations")


## -----------------------------------------------------------------------------
k <- 500
Pbig <- matrix(rexp(k * k), k); Pbig <- Pbig / rowSums(Pbig)
timing <- function(f) { t <- system.time(v <- f(Pbig))["elapsed"]
  c(seconds = unname(t), residual = max(abs(v %*% Pbig - v))) }
signif(rbind(linear = timing(stationary_solve), eigen = timing(stationary_eigen),
             svd = timing(stationary_svd), power = timing(stationary_power),
             gth = timing(stationary_gth)), 3)


## -----------------------------------------------------------------------------
mean_return_time <- function(P, z) {
  others <- setdiff(seq_len(nrow(P)), z)
  h <- numeric(nrow(P))
  h[others] <- solve(diag(length(others)) - P[others, others, drop = FALSE],
                     rep(1, length(others)))
  1 + sum(P[z, ] * h)
}
m_exact <- sapply(1:4, function(z) mean_return_time(P, z))
rbind(mean_return_time = m_exact, one_over_pi = 1 / pi_P)
max(abs(m_exact - 1 / pi_P))


## -----------------------------------------------------------------------------
simulate_chain <- function(P, n, start = 1) {
  cum <- t(apply(P, 1, cumsum)); u <- runif(n); x <- integer(n); x[1] <- start
  for (t in 2:n) x[t] <- sum(u[t] > cum[x[t - 1], ]) + 1
  x
}
path <- simulate_chain(P, 2e5)
m_sim <- sapply(1:4, function(z) mean(diff(which(path == z))))
round(rbind(simulated_return_time = m_sim, exact = m_exact,
            fraction_of_time = tabulate(path, 4) / length(path), pi = pi_P), 4)


## -----------------------------------------------------------------------------
reach <- function(P) {                          # R[i,j] = TRUE if j reachable from i (in >= 0 steps)
  k <- nrow(P); A <- (P > 0) * 1; R <- diag(k)
  for (s in seq_len(k)) R <- ((R + R %*% A) > 0) * 1
  R > 0
}
comm_classes <- function(P) {
  R <- reach(P); C <- R & t(R)
  cls <- unique(lapply(seq_len(nrow(P)), function(i) which(C[i, ])))
  closed <- sapply(cls, function(cl) all(!R[cl, -cl, drop = FALSE]))
  list(classes = cls, closed = closed)
}
str(comm_classes(P))


## -----------------------------------------------------------------------------
Pr <- matrix(c(0.5, 0.5, 0,   0,   0,   0,
               0.2, 0.8, 0,   0,   0,   0,
               0,   0,   0.9, 0.1, 0,   0,
               0,   0,   0.4, 0.6, 0,   0,
               0.1, 0,   0.1, 0,   0.4, 0.4,
               0,   0.2, 0,   0.2, 0.3, 0.3), 6, byrow = TRUE)
is_stochastic(Pr)
cc <- comm_classes(Pr); cc
s <- svd(t(Pr) - diag(6)); round(s$d, 10)    # two zero singular values => 2-dim space of solutions


## -----------------------------------------------------------------------------
pad <- function(v, idx, k) { out <- numeric(k); out[idx] <- v; out }
pi1 <- pad(stationary_solve(Pr[1:2, 1:2]), 1:2, 6)
pi2 <- pad(stationary_solve(Pr[3:4, 3:4]), 3:4, 6)
round(rbind(pi1, pi2), 6)
c(residual_pi1 = max(abs(pi1 %*% Pr - pi1)), residual_pi2 = max(abs(pi2 %*% Pr - pi2)))


## -----------------------------------------------------------------------------
a <- seq(0, 1, by = 0.25)
mix_res <- sapply(a, function(w) { v <- w * pi1 + (1 - w) * pi2; max(abs(v %*% Pr - v)) })
rbind(a = a, residual = mix_res)


## -----------------------------------------------------------------------------
v <- stationary_svd(Pr)


## -----------------------------------------------------------------------------
mat_pow <- function(P, n) { r <- diag(nrow(P)); while (n > 0) {
  if (n %% 2) r <- r %*% P; P <- P %*% P; n <- n %/% 2 }; r }
Pflip <- matrix(c(0, 1, 1, 0), 2)
stationary_solve(Pflip)
mat_pow(Pflip, 100); mat_pow(Pflip, 101)


## -----------------------------------------------------------------------------
Plazy <- 0.5 * (diag(2) + Pflip)
stationary_solve(Plazy); mat_pow(Plazy, 60)


## -----------------------------------------------------------------------------
is_reversible <- function(P, pi, tol = 1e-12) {
  Fl <- diag(pi) %*% P; max(abs(Fl - t(Fl))) < tol
}
is_reversible(P, pi_P)               # brand chain: stationary but NOT reversible
max(abs(Fl - t(Fl)))


## -----------------------------------------------------------------------------
edges <- rbind(c(1,2), c(1,3), c(2,3), c(3,4), c(4,5), c(4,6), c(5,6), c(6,7))
nv <- 7; Adj <- matrix(0, nv, nv)
Adj[edges] <- 1; Adj[edges[, 2:1]] <- 1
deg <- rowSums(Adj)
Pg <- Adj / deg
pi_formula <- deg / (2 * nrow(edges))
round(rbind(degree = deg, formula = pi_formula, computed = stationary_solve(Pg)), 6)
max(abs(pi_formula - stationary_solve(Pg)))
is_reversible(Pg, pi_formula)


## -----------------------------------------------------------------------------
birth_death <- function(p, q) {               # p[i], q[i] for states 0..n (vectors of length n+1)
  n1 <- length(p); B <- matrix(0, n1, n1)
  for (i in 1:n1) { if (i < n1) B[i, i + 1] <- p[i]; if (i > 1) B[i, i - 1] <- q[i]
                    B[i, i] <- 1 - sum(B[i, ]) }
  B
}
bd_formula <- function(p, q) { n1 <- length(p)
  w <- cumprod(c(1, p[-n1] / q[-1])); w / sum(w) }
# an M/M/1-style queue capped at 8: arrivals 0.3, service 0.5 (when busy)
pq <- c(rep(0.3, 8), 0); qq <- c(0, rep(0.5, 8))
Bq <- birth_death(pq, qq)
round(rbind(formula = bd_formula(pq, qq), computed = stationary_solve(Bq)), 6)
max(abs(bd_formula(pq, qq) - stationary_solve(Bq)))


## -----------------------------------------------------------------------------
k5 <- 5; Pc <- matrix(0, k5, k5)
for (i in 1:k5) { Pc[i, i %% k5 + 1] <- 0.7; Pc[i, (i - 2) %% k5 + 1] <- 0.3 }
colSums(Pc)
stationary_solve(Pc)
is_reversible(Pc, rep(1 / k5, k5))


## -----------------------------------------------------------------------------
max_cycle_violation <- function(P) {
  k <- nrow(P); worst <- 0
  for (i in 1:k) for (j in 1:k) for (l in 1:k) {
    worst <- max(worst, abs(P[i,j] * P[j,l] * P[l,i] - P[i,l] * P[l,j] * P[j,i]))
  }
  worst
}
c(brand_chain = max_cycle_violation(P), graph_walk = max_cycle_violation(Pg),
  queue = max_cycle_violation(Bq))


## -----------------------------------------------------------------------------
K <- 30; xs <- 1:K
w <- exp(-(xs - 8)^2 / 8) + 0.6 * exp(-(xs - 22)^2 / 12)     # unnormalised target
target <- w / sum(w)
Pm <- matrix(0, K, K)
for (x in xs) {
  for (y in c(x - 1, x + 1)) if (y >= 1 && y <= K)
    Pm[x, y] <- 0.5 * min(1, w[y] / w[x])                    # propose +-1, each w.p. 1/2
  Pm[x, x] <- 1 - sum(Pm[x, ])                               # rejected proposals stay put
}
is_stochastic(Pm)
max(abs(target %*% Pm - target))       # pi P = pi to machine precision
is_reversible(Pm, target)


## ----metropolis---------------------------------------------------------------
pathm <- simulate_chain(Pm, 3e5, start = 1)
emp <- tabulate(pathm, K) / length(pathm)
tv <- 0.5 * sum(abs(emp - target)); tv
barplot(rbind(target, emp), beside = TRUE, names.arg = xs, col = c("grey40", "skyblue"),
        border = NA, legend.text = c("target pi", "Metropolis, 300k steps"),
        args.legend = list(bty = "n"), main = "Metropolis chain hits its target")


## -----------------------------------------------------------------------------
walk_trunc <- function(p, N) {
  Pt <- matrix(0, N, N)
  for (i in 1:N) { Pt[i, min(i + 1, N)] <- Pt[i, min(i + 1, N)] + p
                   Pt[i, max(i - 1, 1)] <- Pt[i, max(i - 1, 1)] + (1 - p) }
  Pt
}
Ns <- c(10, 50, 200, 800)
tab <- sapply(c(0.4, 0.5, 0.6), function(p)
  sapply(Ns, function(N) stationary_gth(walk_trunc(p, N))[1]))
dimnames(tab) <- list(paste0("N=", Ns), paste0("p=", c(0.4, 0.5, 0.6)))
signif(tab, 6)
c(geometric_limit_pi0_for_p0.4 = 1 - 0.4 / 0.6)


## -----------------------------------------------------------------------------
k <- 30
p_up <- c(rep(1e-3, k - 1), 0); q_dn <- c(0, rep(0.9, k - 1))
Bs <- birth_death(p_up, q_dn)
ref <- bd_formula(p_up, q_dn)
range(ref)
rel_err <- function(v) max(abs(v - ref) / ref)
signif(c(linear = rel_err(stationary_solve(Bs)), eigen = rel_err(stationary_eigen(Bs)),
         gth = rel_err(stationary_gth(Bs))), 3)


## -----------------------------------------------------------------------------
v_lin <- stationary_solve(Bs); v_eig <- stationary_eigen(Bs); v_gth <- stationary_gth(Bs)
show <- c(1, 2, 4, 10, 20, 30)
signif(cbind(state = show - 1, exact = ref[show], linear = v_lin[show],
             eigen = v_eig[show], gth = v_gth[show]), 3)
c(negative_entries_linear = sum(v_lin < 0), negative_entries_eigen = sum(v_eig < 0),
  negative_entries_gth = sum(v_gth < 0))


## ----gthplot------------------------------------------------------------------
plot(0:(k - 1), ref, log = "y", pch = 19, ylim = c(1e-90, 1), xlab = "state",
     ylab = "pi (log scale)", main = "Small stationary probabilities: who gets them right?")
points(0:(k - 1), v_lin, col = "red", pch = 4, cex = 1.2)
points(0:(k - 1), ifelse(v_eig > 0, v_eig, NA), col = "orange", pch = 2)
points(0:(k - 1), v_gth, col = "blue", pch = 1, cex = 1.6)
legend("bottomleft", c("exact (product formula)", "linear solve", "eigenvector (negatives omitted)", "GTH"),
       pch = c(19, 4, 2, 1), col = c("black", "red", "orange", "blue"), bty = "n")
max(abs(v_lin - ref)); max(abs(v_eig - ref))     # absolute errors


## -----------------------------------------------------------------------------
stationary_report <- function(P) {
  stopifnot(is_stochastic(P))
  cc <- comm_classes(P)
  out <- list(n_states = nrow(P), n_classes = length(cc$classes),
              n_closed_classes = sum(cc$closed))
  if (out$n_closed_classes == 1) {
    pi <- stationary_gth_safe(P, cc)
    out$stationary <- round(pi, 6)
    out$residual   <- max(abs(pi %*% P - pi))
    out$reversible <- is_reversible(P, pi, tol = 1e-10)
    out$verdict <- "Unique stationary distribution"
  } else {
    out$verdict <- paste0("Not unique: one extreme stationary distribution per closed class (",
                          out$n_closed_classes, "); every mixture is stationary")
  }
  out
}
# GTH assumes irreducibility; with one closed class plus transient states,
# solve on the closed class and pad with zeros (transient states get 0, [LPW] Prop. 1.28)
stationary_gth_safe <- function(P, cc) {
  cl <- cc$classes[[which(cc$closed)]]
  v <- numeric(nrow(P)); v[cl] <- stationary_gth(P[cl, cl, drop = FALSE])
  setNames(v, rownames(P))
}
str(stationary_report(P))
str(stationary_report(Pg))
stationary_report(Pr)$verdict


## -----------------------------------------------------------------------------
sessionInfo()$R.version$version.string

