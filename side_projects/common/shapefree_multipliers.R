# side_projects/common/shapefree_multipliers.R
#
# Shape-free moisture multipliers, generalised from plot 01 of
# R/31_moisture_function_diagnostics.R (make_bins / fit_binned) so that the moisture variable,
# bin width and reference point can be set. With width = 0.02 and ref_value = 0.10 on VWC
# (fraction) it reproduces the logic of script 31.
#
# Model: y = Fref * ((GPP/GPPmax + n)/(1 + n)) * exp(b4*T) * m[bin(x)], with m = 1 in the
# reference bin (the bin containing ref_value) and m in [0, 20] elsewhere; 10 random starts;
# SEs from the Jacobian, s^2 (J'J)^-1; 95% CI = m +/- 1.96 SE (lower end floored at 0).
# PI decision 2026-12-15 for relative-wetness scales: width 0.05, bins centred so that the
# reference point is a bin centre, merged to >= 20 days as in 31.

suppressPackageStartupMessages(library(minpack.lm))

make_bins_gen <- function(x, width, centre, min_n = 20) {
  start <- centre - width / 2 - ceiling((centre - width / 2 - min(x)) / width) * width
  edges <- seq(start, max(x) + width, by = width)
  b <- cut(x, edges, right = FALSE, labels = FALSE)
  lev <- sort(unique(b))
  grp <- lev; cnt <- table(factor(b, levels = lev))
  repeat {                      # merge small bins into their smaller neighbour (as in 31)
    cn <- tapply(as.numeric(cnt), grp, sum); small <- names(cn)[cn < min_n]
    if (!length(small) || length(cn) == 1) break
    g <- as.numeric(small[1]); ug <- sort(unique(grp)); i <- match(g, ug)
    nb <- if (i == length(ug)) ug[i - 1] else if (i == 1) ug[2] else
      ug[c(i - 1, i + 1)][which.min(cn[as.character(ug[c(i - 1, i + 1)])])]
    grp[grp == g] <- nb
  }
  map <- setNames(grp, lev)
  as.integer(factor(map[as.character(b)]))
}

# d: data frame with y, GPP, T; x: moisture values (same rows); lo/hi: bounds for Fref, n, b4
fit_binned_gen <- function(d, x, ref_value, width, GPPmax, lo_base, hi_base, seed = 2026) {
  set.seed(seed)
  bin <- make_bins_gen(x, width, ref_value)
  mids <- tapply(x, bin, mean); nb <- length(mids)
  ref <- which(tapply(x, bin, function(s) min(s) <= ref_value & max(s) >= ref_value))
  ref <- if (length(ref)) ref[1] else which.min(abs(mids - ref_value))
  free <- setdiff(seq_len(nb), ref)
  pn <- c("Fref", "n", "b4", paste0("m", free))
  lo <- c(lo_base, setNames(rep(0, length(free)), paste0("m", free)))
  hi <- c(hi_base, setNames(rep(20, length(free)), paste0("m", free)))
  model <- function(p) {
    m <- rep(1, nb); m[free] <- p[paste0("m", free)]
    p[["Fref"]] * ((d$GPP / GPPmax + p[["n"]]) / (1 + p[["n"]])) * exp(p[["b4"]] * d$T) * m[bin]
  }
  best <- NULL
  for (i in 1:10) {
    st <- c(Fref = runif(1, 0.3, 1.5), n = runif(1, 0.05, 0.6), b4 = runif(1, 0.02, 0.06),
            setNames(rep(1, length(free)), paste0("m", free)))
    st <- pmin(pmax(st, lo[pn]), hi[pn])
    r <- try(nls.lm(st, lower = lo[pn], upper = hi[pn], fn = function(p) { names(p) <- pn; model(p) - d$y },
                    control = nls.lm.control(maxiter = 500)), silent = TRUE)
    if (!inherits(r, "try-error") && (is.null(best) || sum(r$fvec^2) < sum(best$fvec^2))) best <- r
  }
  p <- best$par; names(p) <- pn
  J <- sapply(seq_along(p), function(j) { h <- 1e-6 * max(1, abs(p[j])); pp <- p; pp[j] <- pp[j] + h
    (model(pp) - model(p)) / h })
  s2 <- sum(best$fvec^2) / (nrow(d) - length(p))
  V <- tryCatch(s2 * solve(crossprod(J)), error = function(e) matrix(NA, length(p), length(p)))
  se <- sqrt(pmax(diag(V), 0)); names(se) <- pn
  m <- rep(1, nb); m[free] <- p[paste0("m", free)]
  mse <- rep(0, nb); mse[free] <- se[paste0("m", free)]
  counts <- as.numeric(table(factor(bin, levels = seq_len(nb))))
  xmin_b <- as.numeric(tapply(x, bin, min)); xmax_b <- as.numeric(tapply(x, bin, max))
  tibble(bin = seq_len(nb), x_mid = as.numeric(mids), x_min = xmin_b, x_max = xmax_b, n_days = counts,
         mult = m, lo95 = pmax(m - 1.96 * mse, 0), hi95 = m + 1.96 * mse, ref = seq_len(nb) == ref,
         at_bound = m <= 1e-6 | m >= 20 - 1e-6)
}
