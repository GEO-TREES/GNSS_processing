# Choosing epochs
# Internal functions; not exported.

# Best quality flag present in a vector of Q values
best_q <- function(q) q[which.min(q_rank[q])]

# Continuous runs of epochs of one solution type (Q value). A run breaks at an
# epoch of another type or at a time gap of more than 5x the usual interval.
runs_of <- function(x, qv) {
  empty <- data.frame(start = integer(0), end = integer(0), dur = numeric(0))
  fix <- x$Q == qv
  if (!any(fix)) return(empty)
  t <- as.numeric(x$datetime)
  step <- if (length(t) > 1) stats::median(diff(t)) else 0
  gap <- c(TRUE, diff(t) > 5 * step)
  new_run <- fix & (gap | !c(FALSE, utils::head(fix, -1)))
  id <- cumsum(new_run)
  id[!fix] <- NA
  i <- seq_along(fix)
  s <- as.integer(tapply(i, id, min))
  e <- as.integer(tapply(i, id, max))
  data.frame(start = s, end = e, dur = t[e] - t[s])
}

fix_runs <- function(x) runs_of(x, 1)

# Reliability of the fixed solution: is there a tight cluster of fixed epochs
# covering enough of the session? The scatter of the fixed epochs is a measured
# precision, unlike the filter's own (formal) standard deviations, which stay
# small even after a false fix.
reliability <- function(x, sd_max = 0.05, min_fix_pct = 25) {
  fx <- x[x$Q == 1, , drop = FALSE]
  n <- nrow(fx)
  pct <- 100 * n / nrow(x)
  sd0 <- function(v) if (length(v) > 1) stats::sd(v) else NA_real_
  sd_e <- sd0(fx$x_utm)
  sd_n <- sd0(fx$y_utm)
  sd_u <- sd0(fx$height.m.)
  sd_lat <- sqrt(sd_e^2 + sd_n^2)
  why <- character(0)
  if (n < 2) {
    why <- "no fixed solution"
  } else {
    if (pct < min_fix_pct) why <- c(why, sprintf("fix %.0f%% < %g%%", pct, min_fix_pct))
    if (sd_lat > sd_max) why <- c(why, sprintf("fixed lateral SD %.3f m > %g m", sd_lat, sd_max))
    if (sd_u > sd_max) why <- c(why, sprintf("fixed vertical SD %.3f m > %g m", sd_u, sd_max))
  }
  list(n = as.integer(n), sd_e = sd_e, sd_n = sd_n, sd_u = sd_u, sd_lat = sd_lat,
    reliable = length(why) == 0,
    reason = if (length(why)) paste(why, collapse = "; ") else "reliable")
}

# Returns the row indices used for the position, a description of the method,
# and whether the position is the median of the selected epochs
select_epochs <- function(x, method, quality, min_run_s, window_min, rel = NULL) {
  out <- select_epochs1(x, method, quality, min_run_s, window_min, rel)
  if (is.null(out$median)) out$median <- FALSE
  out
}

select_epochs1 <- function(x, method, quality, min_run_s, window_min, rel) {
  q <- x$Q
  qq <- match(quality, q_labels)
  q_names <- function(v) paste(q_labels[sort(unique(v), decreasing = FALSE)], collapse = ",")
  last_of <- function(qs, rows = seq_along(q)) {
    i <- rows[q[rows] %in% qs]
    if (length(i)) max(i) else integer(0)
  }

  if (method == "fixed_median" || method == "auto") {
    if (is.null(rel)) rel <- reliability(x)
    if (method == "auto" && !rel$reliable) {
      return(list(idx = length(q),
        method = paste0("auto (unreliable: final epoch, ", q_labels[q[length(q)]], ")")))
    }
    if (rel$n >= 1) {
      return(list(idx = which(q == 1), median = TRUE,
        method = if (method == "auto") "auto (reliable: median of fixed epochs)"
          else "fixed_median"))
    }
    qb <- best_q(q)
    return(list(idx = last_of(qb),
      method = paste0("fixed_median (fallback: last ", q_labels[qb], ")")))
  }

  if (method == "emlid") {
    qb <- best_q(q)
    return(list(idx = last_of(qb), method = "emlid"))
  }

  if (method == "last_q") {
    i <- last_of(qq)
    if (length(i)) return(list(idx = i, method = paste0("last_q (", q_names(qq), ")")))
    qb <- best_q(q)
    return(list(idx = last_of(qb),
      method = paste0("last_q (", q_names(qq), "; fallback: ", q_labels[qb], ")")))
  }

  if (method == "stable") {
    # Try each type in `quality`, best first: use the last run of the first
    # type with a continuous run of at least min_run_s seconds
    last_long_run <- function(qv) {
      r <- runs_of(x, qv)
      r <- r[r$dur >= min_run_s, , drop = FALSE]
      if (nrow(r)) r$end[nrow(r)] else integer(0)
    }
    for (qv in qq[order(q_rank[qq])]) {
      i <- last_long_run(qv)
      if (length(i)) {
        return(list(idx = i,
          method = paste0("stable (", q_labels[qv], " run >= ", min_run_s, " s)")))
      }
    }
    label <- paste0("stable (", q_names(qq), " runs >= ", min_run_s, " s; fallback: ")
    longest_run <- function(qv) {
      r <- runs_of(x, qv)
      k <- max(which(r$dur == max(r$dur)))   # latest of equally long runs
      list(idx = r$end[k], dur = r$dur[k])
    }
    present <- qq[qq %in% q]
    if (length(present)) {
      # Fallback 1: no run is long enough; longest run of the best listed type
      qb <- present[which.min(q_rank[present])]
      lr <- longest_run(qb)
      return(list(idx = lr$idx, method = paste0(label, "longest ", q_labels[qb],
        " run, ", sprintf("%.1f", lr$dur), " s)")))
    }
    # Fallback 2: no listed type present; a long enough run of another type,
    # best first, else the longest run of the best type present
    others <- unique(q)
    for (qv in others[order(q_rank[others])]) {
      i <- last_long_run(qv)
      if (length(i)) {
        return(list(idx = i, method = paste0(label, q_labels[qv], " run)")))
      }
    }
    qb <- best_q(q)
    lr <- longest_run(qb)
    return(list(idx = lr$idx, method = paste0(label, "longest ", q_labels[qb],
      " run, ", sprintf("%.1f", lr$dur), " s)")))
  }

  if (method == "mean") {
    rows <- seq_along(q)
    label <- paste0("mean (", q_names(qq))
    if (!is.null(window_min)) {
      rows <- which(x$datetime >= max(x$datetime) - window_min * 60)
      label <- paste0(label, "; last ", window_min, " min")
    }
    i <- rows[q[rows] %in% qq]
    if (length(i)) return(list(idx = i, method = paste0(label, ")")))
    qb <- best_q(q[rows])
    return(list(idx = rows[q[rows] == qb],
      method = paste0(label, "; fallback: ", q_labels[qb], ")")))
  }
}


