
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# Experiment 13 - MapReduce Phases, Combiners and Partitioners in R
# Data: Weather and Flights (nycflights13)
# ============================================================================

# STEP 0: INSTALL AND LOAD REQUIRED PACKAGE

if (!requireNamespace("nycflights13", quietly = TRUE)) {
  install.packages("nycflights13", repos = "https://cloud.r-project.org")
}

if (!requireNamespace("tibble", quietly = TRUE)) {
  install.packages("tibble", repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages(library(nycflights13))

cat("EXPERIMENT 13 - MapReduce Phases, Combiners and Partitioners in R\n")
cat("=================================================================\n\n")

# Load weather data
wx <- as.data.frame(weather[, c("origin", "month", "temp")])

cat("Weather records:", nrow(wx),
    "| Airports:", paste(unique(wx$origin), collapse = ", "), "\n")

# ----------------------------------------------------------------
# STEP 1: INPUT SPLITS AND MAP PHASE
# ----------------------------------------------------------------

n_splits <- 6

split_id <- cut(seq_len(nrow(wx)), n_splits, labels = FALSE)
splits <- split(wx, split_id)

cat("\n[1] Records per input split:\n")
print(sapply(splits, nrow))

# Mapper function
mapper <- function(chunk) {
  chunk <- chunk[!is.na(chunk$temp), ]
  
  data.frame(
    key = sprintf("%s-%02d", chunk$origin, chunk$month),
    value = chunk$temp
  )
}

mapped <- lapply(splits, mapper)

cat("\nPairs emitted by each mapper:\n")
print(sapply(mapped, nrow))

cat("\nFirst pairs from mapper 1:\n")
print(head(mapped[[1]], 4), row.names = FALSE)

# ----------------------------------------------------------------
# STEP 2: SHUFFLE-SORT AND REDUCE
# ----------------------------------------------------------------

pairs <- do.call(rbind, mapped)
pairs <- pairs[order(pairs$key), ]

groups <- split(pairs$value, pairs$key)

cat("\n[2] After shuffle-sort:", length(groups), "keys\n")

cat("\nValues for key EWR-01 (first 8):\n")
print(head(groups[["EWR-01"]], 8))

# Reducer function
reducer <- function(v) {
  c(
    max = Reduce(max, v),
    min = Reduce(min, v),
    mean = Reduce(`+`, v) / length(v),
    n = length(v)
  )
}

result <- t(sapply(groups, reducer))

cat("\nReducer output (first 6 keys):\n")
print(round(head(result, 6), 2))

# Verify means using aggregate()
check <- aggregate(temp ~ origin + month, data = wx, FUN = mean)

cat("\nMeans match aggregate():",
    isTRUE(all.equal(
      unname(result[, "mean"]),
      check$temp[order(sprintf("%s-%02d", check$origin, check$month))]
    )), "\n")

# ----------------------------------------------------------------
# STEP 3: COMBINERS - WRONG WAY AND RIGHT WAY
# ----------------------------------------------------------------

# Wrong method: local averages
combiner_avg <- function(m) {
  a <- tapply(m$value, m$key, mean)
  
  data.frame(
    key = names(a),
    value = as.vector(a)
  )
}

# Correct method: sum and count
combiner_sumcount <- function(m) {
  s <- tapply(m$value, m$key, sum)
  n <- tapply(m$value, m$key, length)
  
  data.frame(
    key = names(s),
    sum = as.vector(s),
    count = as.vector(n)
  )
}

c_avg <- do.call(rbind, lapply(mapped, combiner_avg))

mean_of_means <- tapply(c_avg$value, c_avg$key, mean)

c_sc <- do.call(rbind, lapply(mapped, combiner_sumcount))

true_mean <- tapply(c_sc$sum, c_sc$key, sum) /
  tapply(c_sc$count, c_sc$key, sum)

cmp <- data.frame(
  key = names(true_mean),
  true_mean = as.vector(true_mean),
  avg_of_avgs = as.vector(mean_of_means[names(true_mean)])
)

cmp$error <- cmp$avg_of_avgs - cmp$true_mean

spread <- table(c_avg$key)

cat("\n[3] Keys spanning more than one split:",
    sum(spread > 1), "\n")

cat("\nKeys where averaging averages is wrong:\n")
print(head(cmp[abs(cmp$error) > 1e-9, ], 8),
      digits = 4, row.names = FALSE)

cat("\nSum/count combiner equals true mean:",
    isTRUE(all.equal(
      as.vector(true_mean),
      unname(result[, "mean"])
    )), "\n")

# ----------------------------------------------------------------
# STEP 4: IN-MAPPER COMBINING
# ----------------------------------------------------------------

in_mapper <- function(chunk) {
  
  h <- new.env(hash = TRUE)
  
  chunk <- chunk[!is.na(chunk$temp), ]
  
  keys <- sprintf("%s-%02d", chunk$origin, chunk$month)
  
  for (i in seq_along(keys)) {
    
    cur <- h[[keys[i]]]
    
    h[[keys[i]]] <- if (is.null(cur)) {
      c(chunk$temp[i], 1)
    } else {
      cur + c(chunk$temp[i], 1)
    }
  }
  
  data.frame(
    key = ls(h),
    sum = sapply(ls(h), function(k) h[[k]][1]),
    count = sapply(ls(h), function(k) h[[k]][2]),
    row.names = NULL
  )
}

im <- do.call(rbind, lapply(splits, in_mapper))

cat("\n[4] Intermediate data comparison:\n")

shuffle <- data.frame(
  method = c(
    "No combiner",
    "Combiner (sum, count)",
    "In-mapper combining"
  ),
  
  pairs = c(
    nrow(pairs),
    nrow(c_sc),
    nrow(im)
  ),
  
  size_KB = round(
    c(
      object.size(pairs),
      object.size(c_sc),
      object.size(im)
    ) / 1024, 1
  )
)

print(shuffle, row.names = FALSE)

cat("\nIn-mapper result equals reducer result:",
    isTRUE(all.equal(
      as.vector(
        tapply(im$sum, im$key, sum) /
          tapply(im$count, im$key, sum)
      ),
      unname(result[, "mean"])
    )), "\n")

# ----------------------------------------------------------------
# STEP 5: HASH PARTITIONER AND REDUCER SKEW
# ----------------------------------------------------------------

hash_key <- function(k) {
  sum(
    utf8ToInt(k) *
      31^(seq_len(nchar(k)) - 1)
  ) %% 2147483647
}

partition <- function(keys, R) {
  sapply(keys, hash_key) %% R + 1
}

fl_keys <- flights$dest

dest_counts <- sort(table(fl_keys), decreasing = TRUE)

cat("\n[5] Flights:", length(fl_keys),
    "records, keyed by", length(dest_counts),
    "destinations\n")

cat("\nBusiest destinations:\n")
print(head(dest_counts, 5))

R <- 3

part_of_key <- partition(names(dest_counts), R)

load <- tapply(as.vector(dest_counts), part_of_key, sum)

cat("\nRecords per reducer (3 reducers):\n")
print(load)

cat("\nImbalance (max / mean load) =",
    round(max(load) / mean(load), 2), "\n")

cat("\nKeys per reducer:\n")
print(table(part_of_key))

cat("\nBusiest destination on each reducer:\n")
print(tapply(
  names(dest_counts),
  part_of_key,
  function(z) z[1]
))

# Reducer load calculation
reducer_load <- function(counts, R) {
  
  l <- tapply(
    as.vector(counts),
    factor(partition(names(counts), R), levels = 1:R),
    sum
  )
  
  ifelse(is.na(l), 0, l)
}

# Salting function
salt <- function(keys, hot, R) {
  ifelse(
    keys %in% hot,
    paste0(keys, "#", seq_along(keys) %% R + 1),
    keys
  )
}

# Load-aware partitioning
greedy_load <- function(counts, R) {
  
  l <- numeric(R)
  
  for (v in as.vector(counts)) {
    j <- which.min(l)
    l[j] <- l[j] + v
  }
  
  l
}

# Imbalance calculation
imb <- function(l) max(l) / mean(l)

hot <- names(dest_counts)[1:10]

skew <- do.call(
  rbind,
  lapply(c(3, 6, 12, 20, 30), function(R) {
    
    data.frame(
      reducers = R,
      
      plain_hash = imb(reducer_load(dest_counts, R)),
      
      salted_top10 = imb(
        reducer_load(table(salt(fl_keys, hot, R)), R)
      ),
      
      load_aware = imb(greedy_load(dest_counts, R)),
      
      ORD_vs_mean_load =
        as.vector(dest_counts[1]) /
        (length(fl_keys) / R)
    )
  })
)

cat("\nImbalance as the number of reducers grows:\n")
print(skew, digits = 3, row.names = FALSE)

# Compare 20 reducers
R20 <- 20

l_plain <- reducer_load(dest_counts, R20)

l_salt <- reducer_load(
  table(salt(fl_keys, hot, R20)),
  R20
)

l_greedy <- greedy_load(dest_counts, R20)

cat("\n20 reducers - busiest reducer:\n")

cat(
  sprintf(
    "Plain hash: %d | Salted: %d | Load-aware: %d records\n",
    max(l_plain),
    max(l_salt),
    max(l_greedy)
  )
)

cat("\nAfter salting, a second job merges sub-keys back together.\n")

# ----------------------------------------------------------------
# STEP 6: VISUALIZATION
# ----------------------------------------------------------------

par(
  mfrow = c(1, 3),
  mar = c(4.5, 4.5, 3, 1)
)

ylim <- c(0, max(l_plain) * 1.05)

# Graph 1: Three reducers
barplot(
  load,
  names.arg = paste0("R", 1:R),
  col = "grey70",
  ylab = "Records",
  main = "3 Reducers - Plain Hash"
)

# Graph 2: Twenty reducers
barplot(
  l_plain,
  names.arg = 1:R20,
  col = "salmon",
  ylim = ylim,
  ylab = "Records",
  las = 2,
  main = "20 Reducers - Plain Hash"
)

abline(h = mean(l_plain), lty = 2)

# Graph 3: Salted keys
barplot(
  l_salt,
  names.arg = 1:R20,
  col = "darkseagreen",
  ylim = ylim,
  ylab = "Records",
  las = 2,
  main = "20 Reducers - Salted Keys"
)

abline(h = mean(l_salt), lty = 2)

par(
  mfrow = c(1, 1),
  mar = c(5, 4, 4, 2) + 0.1
)

cat("\n====================================================\n")
cat("EXPERIMENT 13 COMPLETED SUCCESSFULLY\n")
cat("====================================================\n")
