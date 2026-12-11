
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# EXPERIMENT 16 - RELATIONAL ALGEBRA OPERATIONS USING MAPREDUCE
# Data: babynames package, relations for 1990 and 2015
# ============================================================================

# Install package if not available
if (!requireNamespace("babynames", quietly = TRUE)) {
  install.packages("babynames")
}

suppressPackageStartupMessages({
  library(babynames)
})

cat("EXPERIMENT 16 - Relational Algebra Operations using MapReduce\n")
cat("=============================================================\n\n")

# ---- STEP 1: LOAD DATASET AND CREATE RELATIONS ----

bn <- as.data.frame(babynames)

cat("babynames:", format(nrow(bn), big.mark = ","),
    "rows,", min(bn$year), "-", max(bn$year), "\n")

# Create relations for 1990 and 2015
R90 <- bn[bn$year == 1990, c("name", "sex", "n")]
S15 <- bn[bn$year == 2015, c("name", "sex", "n")]

cat("Relation R (1990):", nrow(R90),
    "tuples | Relation S (2015):", nrow(S15), "tuples\n")

print(head(R90, 3), row.names = FALSE)


# ============================================================================
# MAPREDUCE ENGINE: MAP -> SHUFFLE-SORT -> REDUCE
# ============================================================================

run_mapreduce <- function(input, mapper, reducer = NULL, show = TRUE) {
  
  # MAP PHASE
  pairs <- mapper(input)
  
  if (show) {
    cat("  map output (first 4 of", nrow(pairs), "pairs):\n")
    print(head(pairs, 4), row.names = FALSE)
  }
  
  # MAP-ONLY JOB
  if (is.null(reducer)) {
    return(pairs)
  }
  
  # SHUFFLE AND SORT PHASE
  pairs <- pairs[order(pairs$key, method = "radix"), ]
  
  groups <- split(pairs$value, pairs$key)
  
  if (show) {
    cat("  shuffle: ", length(groups), "distinct keys\n")
  }
  
  # REDUCE PHASE
  out <- Filter(
    Negate(is.null),
    Map(reducer, names(groups), groups)
  )
  
  unlist(out, use.names = FALSE)
}


# ============================================================================
# STEP 2: SELECTION OPERATION
# sigma(n > 5000)(R)
# ============================================================================

cat("\n[1] Selection: sigma(n > 5000)(R)\n")

sel <- run_mapreduce(
  R90,
  function(d) {
    
    keep <- d[d$n > 5000, ]
    
    data.frame(
      key = paste(keep$name, keep$sex, sep = "/"),
      value = keep$n
    )
  }
)

cat("  tuples selected:", nrow(sel), "\n")

# Verify with base R
check_sel <- subset(R90, n > 5000)

cat("  matches base R subset():",
    nrow(sel) == nrow(check_sel), "\n")

cat("  top five:\n")

print(
  head(sel[order(-sel$value), ], 5),
  row.names = FALSE
)


# ============================================================================
# STEP 3: PROJECTION WITH DUPLICATE ELIMINATION
# pi(name)(R)
# ============================================================================

cat("\n[2] Projection: pi(name)(R) - names given to both sexes appear twice in R\n")

proj <- run_mapreduce(
  R90,
  
  function(d) {
    data.frame(
      key = d$name,
      value = d$name
    )
  },
  
  function(k, v) {
    k
  }
)

cat("  tuples in R:", nrow(R90),
    "| distinct names after projection:", length(proj),
    "| duplicates removed:", nrow(R90) - length(proj), "\n")

cat("  matches base R unique():",
    setequal(proj, unique(R90$name)), "\n")

# Identify names used by both sexes
both_sex <- intersect(
  R90$name[R90$sex == "F"],
  R90$name[R90$sex == "M"]
)

cat("  examples of names used for both sexes:",
    paste(head(both_sex, 8), collapse = ", "), "\n")


# ============================================================================
# STEP 4: UNION AND INTERSECTION
# ============================================================================

# Tagged mapper for both relations
tagged_mapper <- function(d) {
  
  data.frame(
    key = c(d$R$name, d$S$name),
    
    value = c(
      rep("R", nrow(d$R)),
      rep("S", nrow(d$S))
    )
  )
}

input <- list(
  R = R90,
  S = S15
)

# ---- UNION ----

cat("\n[3] Union: pi(name)(R) U pi(name)(S)\n")

uni <- run_mapreduce(
  input,
  tagged_mapper,
  function(k, v) k
)

cat("  names in either year:", length(uni),
    "| matches union():",
    setequal(uni, union(R90$name, S15$name)), "\n")


# ---- INTERSECTION ----

cat("\n    Intersection: pi(name)(R) n pi(name)(S)\n")

inter <- run_mapreduce(
  input,
  tagged_mapper,
  
  function(k, v) {
    if (all(c("R", "S") %in% v)) {
      k
    } else {
      NULL
    }
  },
  
  show = FALSE
)

cat("  names in both years:", length(inter),
    "| matches intersect():",
    setequal(inter, intersect(R90$name, S15$name)), "\n")


# ============================================================================
# STEP 5: DIFFERENCE OPERATION
# pi(name)(R) - pi(name)(S)
# ============================================================================

cat("\n[4] Difference: pi(name)(R) - pi(name)(S)\n")

diff_rs <- run_mapreduce(
  input,
  tagged_mapper,
  
  function(k, v) {
    if (all(v == "R")) {
      k
    } else {
      NULL
    }
  },
  
  show = FALSE
)

cat("  names used in 1990 but not in 2015:",
    length(diff_rs),
    "| matches setdiff():",
    setequal(diff_rs, setdiff(R90$name, S15$name)), "\n")

# Most popular names that disappeared
gone <- aggregate(
  n ~ name,
  data = R90[R90$name %in% diff_rs, ],
  FUN = sum
)

cat("  most popular 1990 names that had disappeared by 2015:\n")

print(
  head(gone[order(-gone$n), ], 10),
  row.names = FALSE
)

# Reverse difference
new15 <- setdiff(S15$name, R90$name)

cat("  (reverse difference, new in 2015:",
    length(new15), "names)\n")


# ============================================================================
# STEP 6: SUMMARY OF ALL OPERATIONS
# COMPARE MAPREDUCE RESULTS WITH BASE R
# ============================================================================

summary_tab <- data.frame(
  
  operation = c(
    "Selection n > 5000",
    "Projection on name",
    "Union",
    "Intersection",
    "Difference R - S"
  ),
  
  mapper_emits = c(
    "(name/sex, n) if n > 5000",
    "(name, name)",
    "(name, tag)",
    "(name, tag)",
    "(name, tag)"
  ),
  
  reducer_rule = c(
    "none (map-only)",
    "emit key once",
    "emit key once",
    "emit if tags R and S",
    "emit if only tag R"
  ),
  
  result_size = c(
    nrow(sel),
    length(proj),
    length(uni),
    length(inter),
    length(diff_rs)
  ),
  
  base_R_size = c(
    nrow(check_sel),
    length(unique(R90$name)),
    length(union(R90$name, S15$name)),
    length(intersect(R90$name, S15$name)),
    length(setdiff(R90$name, S15$name))
  )
)

cat("\n[5] Summary:\n")

print(
  summary_tab,
  right = FALSE,
  row.names = FALSE
)

cat("All results agree with base R:",
    all(summary_tab$result_size == summary_tab$base_R_size),
    "\n")


# ============================================================================
# STEP 7: VISUALIZATION - FIGURE 16.1
# ============================================================================

vals <- c(
  "only 1990" = length(diff_rs),
  "both" = length(inter),
  "only 2015" = length(new15)
)

barplot(
  vals,
  col = c("salmon", "mediumpurple", "lightblue"),
  ylab = "Distinct names",
  main = "Names in 1990 and 2015 (Difference, Intersection, Difference)"
)


# ============================================================================
# FINAL RESULT
# ============================================================================

cat("\n=============================================================\n")
cat("EXPERIMENT 16 COMPLETED SUCCESSFULLY\n")
cat("=============================================================\n")

cat("RESULT: Relational algebra operations using MapReduce",
    "were successfully implemented and verified against base R.\n")
