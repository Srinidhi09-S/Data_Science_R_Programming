
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 15 - MATRIX-MATRIX MULTIPLICATION USING MAPREDUCE
# Data: MovieLense and MovieLenseMeta (recommenderlab)
# ============================================================================

suppressPackageStartupMessages({
  library(recommenderlab)
  library(Matrix)
})

cat("EXPERIMENT 15 - Matrix-Matrix Multiplication using MapReduce\n")
cat("============================================================\n\n")

# ---- STEP 1: LOAD DATASETS ----

data("MovieLense", package = "recommenderlab")
data("MovieLenseMeta", package = "recommenderlab")

R_sp <- as(MovieLense, "dgCMatrix")

meta <- as.data.frame(MovieLenseMeta)

# Select genre columns
genre_cols <- setdiff(
  names(meta)[vapply(meta, is.numeric, logical(1))],
  "year"
)

# Align metadata with movie columns
movie_names <- colnames(R_sp)

if (!is.null(rownames(meta)) &&
    all(movie_names %in% rownames(meta))) {
  meta <- meta[match(movie_names, rownames(meta)), ]
} else if ("title" %in% names(meta) &&
           all(movie_names %in% as.character(meta$title))) {
  meta <- meta[match(movie_names, as.character(meta$title)), ]
} else if (nrow(meta) != ncol(R_sp)) {
  stop("Movie metadata cannot be aligned with MovieLense.")
} else {
  warning("Using package metadata row order.")
}

G <- as.matrix(meta[, genre_cols, drop = FALSE])
storage.mode(G) <- "numeric"
G[is.na(G)] <- 0
rownames(G) <- movie_names

# Convert R into triplet records
Rt <- summary(R_sp)

R_rec <- data.frame(
  m = "R",
  i = Rt$i,
  j = Rt$j,
  v = Rt$x
)

# Convert G into non-zero records
Gnz <- which(G != 0, arr.ind = TRUE)

G_rec <- data.frame(
  m = "G",
  j = Gnz[, 1],
  k = Gnz[, 2],
  v = G[Gnz]
)

cat("[1] R: ", nrow(R_sp), "users x ",
    ncol(R_sp), "movies, ", nrow(R_rec),
    " non-zero ratings ( ",
    round(100 * nrow(R_rec) / prod(dim(R_sp)), 2),
    "% filled)\n", sep = "")

cat("    G: ", nrow(G), "movies x ",
    ncol(G), "genres, ", nrow(G_rec),
    " non-zero genre flags\n", sep = "")

cat("Genres:", paste(genre_cols, collapse = ", "), "\n")

cat("First records of R:\n")
print(head(R_rec, 3), row.names = FALSE)

cat("First records of G:\n")
print(head(G_rec, 3), row.names = FALSE)


# ---- STEP 2: TWO-PASS METHOD, JOB 1 ----

t0 <- Sys.time()

map1 <- rbind(
  data.frame(
    key = R_rec$j,
    tag = "R",
    idx = R_rec$i,
    v = R_rec$v
  ),
  data.frame(
    key = G_rec$j,
    tag = "G",
    idx = G_rec$k,
    v = G_rec$v
  )
)

cat("\n[2] Job 1 map: every entry keyed by its movie index j ->",
    nrow(map1), "pairs\n")

Rpart <- map1[map1$tag == "R", ]
Gpart <- map1[map1$tag == "G", ]

joined <- merge(
  Rpart,
  Gpart,
  by = "key",
  suffixes = c(".R", ".G")
)

job1_out <- data.frame(
  i = joined$idx.R,
  k = joined$idx.G,
  prod = joined$v.R * joined$v.G
)

cat("Job 1 reduce: products r_ij * g_jk emitted =",
    nrow(job1_out), "\n")

print(head(job1_out, 4), row.names = FALSE)


# ---- STEP 3: TWO-PASS METHOD, JOB 2 ----

key2 <- paste(job1_out$i, job1_out$k)

sums <- rowsum(job1_out$prod, key2)

ik <- do.call(
  rbind,
  strsplit(rownames(sums), " ", fixed = TRUE)
)

P_two <- matrix(
  0,
  nrow(R_sp),
  ncol(G),
  dimnames = list(rownames(R_sp), genre_cols)
)

P_two[cbind(
  as.integer(ik[, 1]),
  as.integer(ik[, 2])
)] <- sums[, 1]

t_two <- as.numeric(
  difftime(Sys.time(), t0, units = "secs")
)

cat("\n[3] Job 2 reduce: cells of P computed =",
    nrow(sums), "in", round(t_two, 2), "s\n")

print(P_two[1:5, 1:6])


# ---- STEP 4: ONE-PASS METHOD (FIRST 200 USERS) ----

users <- 200

Rs <- R_rec[R_rec$i <= users, ]

t0 <- Sys.time()

map_R <- data.frame(
  i = rep(Rs$i, each = ncol(G)),
  k = rep(seq_len(ncol(G)), times = nrow(Rs)),
  tag = "R",
  j = rep(Rs$j, each = ncol(G)),
  v = rep(Rs$v, each = ncol(G))
)

map_G <- data.frame(
  i = rep(seq_len(users), times = nrow(G_rec)),
  k = rep(G_rec$k, each = users),
  tag = "G",
  j = rep(G_rec$j, each = users),
  v = rep(G_rec$v, each = users)
)

cat("\n[4] One-pass map (first", users, "users): R entries sent to",
    ncol(G), "cells each, G entries to", users,
    "cells each ->", nrow(map_R) + nrow(map_G), "pairs\n")

cell <- merge(
  map_R,
  map_G,
  by = c("i", "k", "j"),
  suffixes = c(".R", ".G")
)

P_one <- matrix(
  0,
  users,
  ncol(G),
  dimnames = list(rownames(R_sp)[1:users], genre_cols)
)

agg <- aggregate(
  x = list(p = cell$v.R * cell$v.G),
  by = list(i = cell$i, k = cell$k),
  FUN = sum
)

P_one[cbind(agg$i, agg$k)] <- agg$p

t_one <- as.numeric(
  difftime(Sys.time(), t0, units = "secs")
)

cat("One-pass reduce done in",
    round(t_one, 2), "s\n")


# ---- STEP 5: VERIFY RESULTS AND COMPARE METHODS ----

P_true <- as.matrix(R_sp %*% G)

cat("\n[5] Two-pass result equals R %*% G :",
    isTRUE(all.equal(
      P_two,
      P_true,
      check.attributes = FALSE
    )), "\n")

cat("One-pass result equals R %*% G (first",
    users, "users):",
    isTRUE(all.equal(
      P_one,
      P_true[1:users, , drop = FALSE],
      check.attributes = FALSE
    )), "\n")

nR <- nrow(R_rec)
nG <- nrow(G_rec)

pairs_tab <- data.frame(
  method = c("Two-pass (2 jobs)", "One-pass (1 job)"),
  map_pairs_full_data = c(
    nR + nG + nrow(job1_out),
    nR * ncol(G) + nG * nrow(R_sp)
  ),
  jobs = c(2, 1)
)

cat("Key-value pairs sent through the shuffle for the full",
    nrow(R_sp), "x", ncol(G), "product:\n")

print(
  format(pairs_tab, big.mark = ","),
  row.names = FALSE
)

# ---- TOP GENRE ANALYSIS ----

top_genre <- genre_cols[
  apply(P_true, 1, which.max)
]

cat("\nEach user's top genre by total rating weight (number of users):\n")

print(sort(table(top_genre), decreasing = TRUE))

# ---- USER 1 GENRE PROFILE ----

row_totals <- rowSums(P_true)

share <- sweep(
  P_true,
  1,
  ifelse(row_totals == 0, 1, row_totals),
  "/"
)

cat("\nUser 1 genre profile (share of rating weight):\n")

print(
  round(
    sort(share[1, ], decreasing = TRUE)[1:6],
    3
  )
)

# ---- FIGURE 15.1: BAR CHART ----

par(mar = c(7, 4.5, 4, 2))

barplot(
  colSums(P_true) / 1000,
  las = 2,
  col = "slateblue",
  ylab = "Total rating weight (thousands)",
  main = "Column sums of P = R G (all users)"
)

par(mar = c(5, 4, 4, 2) + 0.1)

cat("\nEXPERIMENT 15 COMPLETED SUCCESSFULLY\n")
