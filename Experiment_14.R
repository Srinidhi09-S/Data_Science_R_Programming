
# ============================================================================
# ADM12 - FOUNDATION OF DATA SCIENCE USING R
# Experiment 14 - Hadoop Streaming Mapper and Reducer Scripts in R
#                  for an Inverted Index
# Data: austen_books() (janeaustenr); stop words from tm
# ============================================================================

# STEP 0: INSTALL AND LOAD REQUIRED PACKAGES

packages <- c("janeaustenr", "tm")

for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

suppressPackageStartupMessages({
  library(janeaustenr)
  library(tm)
})

cat("EXPERIMENT 14 - Hadoop Streaming Scripts in R for an Inverted Index\n")
cat("===================================================================\n\n")

# Create output directory

job_dir <- file.path("output", "exp14_job")

unlink(job_dir, recursive = TRUE)
dir.create(job_dir, recursive = TRUE)

job_dir <- normalizePath(job_dir, winslash = "/")

rscript <- file.path(R.home("bin"), "Rscript")

# ----------------------------------------------------------------
# STEP 1: WRITE INPUT FILE AND CREATE INPUT SPLITS
# ----------------------------------------------------------------

books <- austen_books()

codes <- c(
  "Sense & Sensibility" = "SAS",
  "Pride & Prejudice" = "PAP",
  "Mansfield Park" = "MAP",
  "Emma" = "EMM",
  "Northanger Abbey" = "NOA",
  "Persuasion" = "PER"
)

books$code <- codes[as.character(books$book)]

books$line <- ave(
  seq_along(books$text),
  books$book,
  FUN = seq_along
)

books <- books[nzchar(trimws(books$text)), ]

input_file <- file.path(job_dir, "austen_input.txt")

writeLines(
  paste(books$code, books$line, books$text, sep = "\t"),
  input_file,
  useBytes = TRUE
)

writeLines(
  stopwords("english"),
  file.path(job_dir, "stopwords.txt")
)

cat("[1] Input file:", nrow(books), "non-empty lines,",
    round(file.size(input_file) / 1024^2, 2), "MB\n")

print(table(books$code))

# Create input splits

block_size <- 1024 * 1024

all_lines <- readLines(input_file, encoding = "UTF-8")

bytes <- cumsum(nchar(all_lines, type = "bytes") + 1)

split_no <- (bytes - 1) %/% block_size + 1

split_files <- character(0)

for (s in sort(unique(split_no))) {
  
  f <- file.path(job_dir, sprintf("split_%02d.txt", s))
  
  writeLines(
    all_lines[split_no == s],
    f,
    useBytes = TRUE
  )
  
  split_files <- c(split_files, f)
}

cat("\nInput splits:\n")

print(
  data.frame(
    split = basename(split_files),
    lines = as.vector(table(split_no)),
    first_line = sapply(
      split(all_lines, split_no),
      function(z) substr(gsub("\t", " | ", z[1]), 1, 34)
    ),
    row.names = NULL
  )
)

# ----------------------------------------------------------------
# STEP 2: CREATE MAPPER SCRIPT
# ----------------------------------------------------------------

mapper_code <- '#!/usr/bin/env Rscript

# mapper.R - Hadoop Streaming mapper
# Emits word<TAB>book:line

args <- commandArgs(trailingOnly = TRUE)

stop_words <- readLines(
  if (length(args)) args[1] else "stopwords.txt"
)

con <- file("stdin", open = "r")

while (length(lines <- readLines(con, n = 5000, warn = FALSE)) > 0) {

  parts <- strsplit(lines, "\\t", fixed = FALSE)

  id <- vapply(
    parts,
    function(p) paste0(p[1], ":", p[2]),
    character(1)
  )

  text <- vapply(
    parts,
    function(p) if (length(p) >= 3) p[3] else "",
    character(1)
  )

  words <- strsplit(
    gsub("[^a-z]+", " ", tolower(text)),
    " +"
  )

  n <- lengths(words)

  w <- unlist(words)
  ids <- rep(id, n)

  keep <- nchar(w) >= 3 & !(w %in% stop_words)

  if (any(keep)) {
    writeLines(paste0(w[keep], "\\t", ids[keep]))
  }
}

close(con)
'

writeLines(mapper_code, file.path(job_dir, "mapper.R"))

# ----------------------------------------------------------------
# STEP 3: CREATE REDUCER SCRIPT
# ----------------------------------------------------------------

reducer_code <- '#!/usr/bin/env Rscript

# reducer.R - Hadoop Streaming reducer
# Builds posting lists for each word

con <- file("stdin", open = "r")

current <- NULL
postings <- character(0)

emit <- function() {

  if (is.null(current)) return(invisible())

  book <- sub(":.*$", "", postings)

  tf <- table(book)

  cat(
    current, "\\t",
    length(tf), "\\t",
    length(postings), "\\t",
    paste(names(tf), as.vector(tf), sep = "=", collapse = ","), "\\t",
    paste(postings, collapse = " "),
    "\\n",
    sep = ""
  )
}

while (length(lines <- readLines(con, n = 20000, warn = FALSE)) > 0) {

  key <- sub("\\t.*$", "", lines)

  val <- sub("^[^\\t]*\\t", "", lines)

  r <- rle(key)

  ends <- cumsum(r$lengths)

  starts <- ends - r$lengths + 1

  for (i in seq_along(r$values)) {

    v <- val[starts[i]:ends[i]]

    if (!is.null(current) && r$values[i] == current) {

      postings <- c(postings, v)

    } else {

      emit()

      current <- r$values[i]

      postings <- v
    }
  }
}

emit()

close(con)
'

writeLines(reducer_code, file.path(job_dir, "reducer.R"))

cat("\n[2] mapper.R and [3] reducer.R created successfully.\n")

# ----------------------------------------------------------------
# STEP 4: EXECUTE MAPREDUCE JOB
# ----------------------------------------------------------------

t0 <- Sys.time()

map_out <- character(0)

for (f in split_files) {
  
  out <- sub("split_", "map_out_", f)
  
  system2(
    rscript,
    c(
      shQuote(file.path(job_dir, "mapper.R")),
      shQuote(file.path(job_dir, "stopwords.txt"))
    ),
    stdin = f,
    stdout = out
  )
  
  map_out <- c(map_out, out)
}

pairs <- unlist(
  lapply(map_out, readLines, encoding = "UTF-8")
)

cat("\n[4] Map phase:", length(map_out),
    "mappers emitted", length(pairs), "pairs\n")

cat("\nSample mapper output:\n")

print(head(pairs, 5))

# Shuffle and sort

keys <- sub("\t.*$", "", pairs)

sorted <- pairs[order(keys, method = "radix")]

sorted_file <- file.path(job_dir, "sorted_pairs.txt")

writeLines(sorted, sorted_file, useBytes = TRUE)

# Reduce phase

index_file <- file.path(job_dir, "inverted_index.txt")

system2(
  rscript,
  shQuote(file.path(job_dir, "reducer.R")),
  stdin = sorted_file,
  stdout = index_file
)

cat(
  "\nShuffle-sort completed; reduce phase wrote",
  length(readLines(index_file)),
  "index entries in",
  round(as.numeric(difftime(
    Sys.time(), t0, units = "secs"
  )), 1),
  "seconds\n"
)

# ----------------------------------------------------------------
# STEP 5: SEARCH THE INVERTED INDEX
# ----------------------------------------------------------------

idx <- read.delim(
  index_file,
  header = FALSE,
  quote = "",
  stringsAsFactors = FALSE,
  col.names = c("word", "df", "total", "tf", "postings")
)

cat("\n[5] Index entries:", nrow(idx),
    "| Most frequent words:\n")

print(
  head(
    idx[order(-idx$total), c("word", "df", "total", "tf")],
    8
  ),
  row.names = FALSE
)

# Lookup function

lookup <- function(w) {
  
  result <- idx$postings[idx$word == w]
  
  if (length(result) == 0) {
    return(character(0))
  }
  
  strsplit(result[1], " ")[[1]]
}

# Search for a word

cat("\nQuery 'pride':\n")

print(
  idx[idx$word == "pride",
      c("word", "df", "total", "tf")],
  row.names = FALSE
)

# AND query

both <- intersect(
  lookup("elizabeth"),
  lookup("darcy")
)

cat(
  "\nAND query 'elizabeth darcy':",
  "lines containing both words =",
  length(both),
  "\n"
)

show <- head(both, 3)

for (p in show) {
  
  b <- sub(":.*", "", p)
  
  l <- as.integer(sub(".*:", "", p))
  
  cat(
    " ", p, "->",
    substr(
      books$text[books$code == b & books$line == l],
      1, 70
    ),
    "\n"
  )
}

# ----------------------------------------------------------------
# STEP 6: TF-IDF RANKING
# ----------------------------------------------------------------

tfidf_rank <- function(query) {
  
  terms <- strsplit(tolower(query), " ")[[1]]
  
  score <- setNames(numeric(length(codes)), codes)
  
  for (t in terms[terms %in% idx$word]) {
    
    row <- idx[idx$word == t, ]
    
    tf <- strsplit(
      strsplit(row$tf, ",")[[1]],
      "="
    )
    
    idf <- log(length(codes) / row$df)
    
    for (z in tf) {
      
      score[z[1]] <- score[z[1]] +
        as.numeric(z[2]) * idf
    }
  }
  
  sort(score, decreasing = TRUE)
}

q <- "navy captain"

cat(
  sprintf(
    "\nTF-IDF ranking of books for query '%s':\n",
    q
  )
)

ranking <- tfidf_rank(q)

print(round(ranking, 2))

# ----------------------------------------------------------------
# STEP 7: VISUALIZATION
# ----------------------------------------------------------------

barplot(
  ranking,
  col = "steelblue",
  ylab = "TF-IDF Score",
  main = sprintf(
    "Books Ranked for Query '%s'",
    q
  ),
  las = 2
)

# ----------------------------------------------------------------
# STEP 8: HADOOP CLUSTER COMMAND
# ----------------------------------------------------------------

cat("\nCommand to run the same job on a Hadoop cluster:\n")

cat("hdfs dfs -put austen_input.txt /user/student/austen/\n")

cat(
  "hadoop jar $HADOOP_HOME/share/hadoop/tools/lib/hadoop-streaming-*.jar \\\n",
  "  -files mapper.R,reducer.R,stopwords.txt \\\n",
  "  -input /user/student/austen/austen_input.txt -output /user/student/austen_index \\\n",
  "  -mapper \"Rscript mapper.R stopwords.txt\" -reducer \"Rscript reducer.R\"\n",
  sep = ""
)

cat("\n====================================================\n")
cat("EXPERIMENT 14 COMPLETED SUCCESSFULLY\n")
cat("====================================================\n")

cat("\nOutput files are saved in:", job_dir, "\n")
