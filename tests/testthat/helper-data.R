find_workshop_root <- function() {
  env_root <- Sys.getenv("KIT_WORKSHOP_ROOT", unset = "")
  if (nzchar(env_root) && dir.exists(file.path(env_root, "data"))) {
    return(normalizePath(env_root, winslash = "/", mustWork = FALSE))
  }
  cur <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:6) {
    if (dir.exists(file.path(cur, "data")) && file.exists(file.path(cur, "data/sim_t1.csv"))) {
      return(cur)
    }
    parent <- dirname(cur)
    if (identical(parent, cur)) break
    cur <- parent
  }
  NULL
}

make_synthetic_long <- function(n_id = 80L,
                                waves = c("T1", "T2", "T3"),
                                n_items = 6L,
                                prefix = "a",
                                id_prefix = "SYNTH_ID_",
                                seed = 42L) {
  set.seed(seed)
  rows <- lapply(seq_along(waves), function(w_idx) {
    df <- data.frame(
      id = sprintf("%s%04d", id_prefix, seq_len(n_id)),
      wave = waves[w_idx],
      stringsAsFactors = FALSE
    )
    for (j in seq_len(n_items)) {
      col <- sprintf("%s%02d", prefix, j)
      probs <- stats::plogis(rnorm(n_id, mean = (w_idx - 2) * 0.4, sd = 0.8))
      df[[col]] <- 1L + stats::rbinom(n_id, size = 3L, prob = probs)
    }
    df
  })
  do.call(rbind, rows)
}
