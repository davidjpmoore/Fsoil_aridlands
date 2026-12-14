# 00_setup.R --------------------------------------------------------------

# Packages
pkgs <- c(
  "dplyr","tidyr","readr","lubridate","ggplot2","ggpubr","purrr","stringr",
  "minpack.lm","broom","scales","rlang"
)
invisible(lapply(pkgs, require, character.only = TRUE))

# Folders
dir.create("review/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("out/derived", recursive = TRUE, showWarnings = FALSE)

# Plot theme
theme_set(
  theme_bw(base_size = 12) +
    theme(panel.grid = element_blank(),
          axis.ticks.length = unit(2, "pt"))
)

# Saver
save_plot <- function(p, filename, w=7, h=5, dpi=150) {
  ggsave(file.path("review/figures", filename), p, width = w, height = h, dpi = dpi, bg = "white")
}

# Safe bounded nlsLM
`%||%` <- function(a,b) if (is.null(a)) b else a
fit_nlsLM <- function(formula, data, start, lower=NULL, upper=NULL, ...) {
  nlsLM(formula, data = data, start = start,
        lower = lower %||% rep(-Inf, length(start)),
        upper = upper %||% rep( Inf, length(start)),
        control = nls.lm.control(maxiter = 1000), ...)
}

# Metrics
rmse <- function(obs, mod) sqrt(mean((obs - mod)^2, na.rm=TRUE))
mape <- function(obs, mod) mean(abs((mod - obs)/obs), na.rm=TRUE)*100
rsq  <- function(obs, mod) cor(obs, mod, use="complete.obs")^2   # squared correlation; not used for reported metrics
# Reported R^2 for every model (Reco and Rsoil): Nash-Sutcliffe form,
# 1 - SSE/SST over complete pairs. Can be negative when a model does worse
# than the observed mean; unlike cor^2 it penalises bias and wrong slope.
r2_nse <- function(obs, mod) {
  ok <- is.finite(obs) & is.finite(mod)
  if (sum(ok) < 2) return(NA_real_)
  1 - sum((obs[ok] - mod[ok])^2) / sum((obs[ok] - mean(obs[ok]))^2)
}
# Gaussian least-squares AIC (up to a constant): n*log(RSS/n) + 2k.
# n must be the number of residuals that produced RSS.
aic_ls <- function(rss, n, k) n * log(rss / n) + 2 * k
# One-row summary of an nlsLM fit: estimates, standard errors, n_obs, RSS, AIC
# and the names of any parameters sitting on a bound (within 1e-6 relative).
# SEs of parameters at a bound are not meaningful and should not be quoted.
fit_params_row <- function(fit, model, lower, upper) {
  co  <- summary(fit)$coefficients
  est <- co[, "Estimate"]; se <- co[, "Std. Error"]
  tol <- 1e-6 * pmax(1, abs(c(lower[names(est)], upper[names(est)])))
  at  <- names(est)[abs(est - lower[names(est)]) <= tol[seq_along(est)] |
                    abs(est - upper[names(est)]) <= tol[length(est) + seq_along(est)]]
  r <- residuals(fit)
  row <- tibble(model = model, n_obs = length(r))
  for (nm in names(est)) {
    row[[nm]] <- unname(est[nm]); row[[paste0(nm, "_se")]] <- unname(se[nm])
  }
  row$RSS <- sum(r^2)
  row$AIC <- aic_ls(sum(r^2), length(r), length(est))
  row$at_bound <- if (length(at)) paste(at, collapse = ";") else ""
  row$bounds <- paste(sprintf("%s[%g,%g]", names(est), lower[names(est)], upper[names(est)]), collapse = " ")
  row
}
# Mean bias error: mean(predicted - observed); positive = model overestimates
mbe  <- function(obs, mod) mean(mod - obs, na.rm=TRUE)



# --- search helpers ------------------------------------------------------

# Grep a directory of scripts for lines that (likely) create/assign a target object
search_assignments <- function(targets, dir = "R") {
  stopifnot(dir.exists(dir))
  files <- list.files(dir, pattern = "\\.[Rr]$", full.names = TRUE)
  if (!length(files)) stop("No R scripts found in: ", dir)
  
  assign_patterns <- function(t) {
    # assignment patterns (left-hand side)
    c(
      sprintf("(^|\\s)%s\\s*<-", t),                  # name <-
      sprintf("(^|\\s)%s\\s*=\\s*[^=]", t),           # name = (not ==)
      sprintf("assign\\s*\\(\\s*['\"]%s['\"]", t),    # assign("name", ...)
      sprintf("mutate\\s*\\([^)]*\\b%s\\s*=", t)      # mutate(..., name = ...)
    )
  }
  
  use_patterns <- function(t) {
    # generic uses (read joins, selects, filters) — for context
    c(
      sprintf("\\b%s\\b", t),
      sprintf("select\\s*\\([^)]*\\b%s\\b", t),
      sprintf("left_join\\s*\\([^)]*\\b%s\\b", t),
      sprintf("right_join\\s*\\([^)]*\\b%s\\b", t),
      sprintf("inner_join\\s*\\([^)]*\\b%s\\b", t),
      sprintf("filter\\s*\\([^)]*\\b%s\\b", t)
    )
  }
  
  results <- list()
  
  for (t in targets) {
    pats <- c(assign_patterns(t), use_patterns(t))
    hits <- list()
    
    for (f in files) {
      lines <- readLines(f, warn = FALSE)
      matched <- integer()
      which_lines <- integer()
      
      for (p in unique(pats)) {
        w <- grep(p, lines, perl = TRUE)
        if (length(w)) {
          which_lines <- unique(c(which_lines, w))
        }
      }
      
      if (length(which_lines)) {
        hits[[basename(f)]] <- data.frame(
          file = basename(f),
          line = which_lines,
          text = lines[which_lines],
          stringsAsFactors = FALSE
        )
      }
    }
    
    results[[t]] <- if (length(hits)) {
      do.call(rbind, hits[order(names(hits))])
    } else {
      data.frame(file = character(), line = integer(), text = character())
    }
  }
  
  results
}

# Pretty-print the results for quick scanning
print_assignment_hits <- function(hitlist) {
  for (nm in names(hitlist)) {
    cat("\n==== ", nm, " ====\n", sep = "")
    df <- hitlist[[nm]]
    if (!nrow(df)) {
      cat("  (no matches)\n")
    } else {
      df <- df[order(df$file, df$line), ]
      apply(df, 1, function(r) {
        cat(sprintf("  %s:%d  %s\n", r["file"], as.integer(r["line"]), r["text"]))
      })
    }
  }
  invisible(hitlist)
}

