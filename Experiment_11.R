# ============================================================================
# ADM12 Foundation of Data Science using R
# Experiment 11 - Reading Data into R, Nested Lists and an S3 Class for
#                 Data Quality
# ============================================================================

# Install required packages if they are not already installed
packages <- c("readr", "repurrrsive")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1),
                                     quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

suppressPackageStartupMessages({
  library(readr)
  library(repurrrsive)
})

cat("EXPERIMENT 11 - Reading Data into R, Nested Lists and an S3 Class\n")
cat("=================================================================\n\n")

# Create output folder
dir.create("output", showWarnings = FALSE, recursive = TRUE)

# ---- Step 1: Read files of different layouts ----
cat("[1] Example files shipped with readr:\n")
print(readr_example())

# (a) Fixed-width text file
fwf <- read.fwf(
  readr_example("fwf-sample.txt"),
  widths = c(20, 10, 12),
  col.names = c("name", "state", "code"),
  strip.white = TRUE
)
cat("\n(a) Fixed-width file:\n")
print(fwf)

# (b) EPA 1978 car guide
epa_file <- readr_example("epa78.txt")
epa_lines <- readLines(epa_file)
cat("\n(b) EPA file: line length =", unique(nchar(epa_lines)), "\n")
writeLines(epa_lines[1:min(2, length(epa_lines))])

epa <- read.fwf(
  epa_file,
  widths = c(37, 2, 4, 3, 6, 3, 5, 3, 5, 3, -8, 21, 8),
  col.names = c(
    "model", "class",
    paste0(c("pass", "lugg"), rep(1:4, each = 2)),
    "model_again", "record_id"
  ),
  strip.white = TRUE,
  colClasses = c("character", "integer", rep("integer", 8),
                 "character", "character")
)

epa$maker_code <- substr(epa$record_id, 3, 5)
is_maker <- as.integer(substr(epa$record_id, 6, 8)) < 50
makers <- setNames(epa$model[is_maker], epa$maker_code[is_maker])
epa$maker <- unname(makers[epa$maker_code])

cars <- epa[!is_maker & !is.na(epa$class), ]

volume_cols <- c(paste0("pass", 1:4), paste0("lugg", 1:4))
cars$max_volume <- apply(
  cars[, volume_cols, drop = FALSE],
  1,
  function(v) {
    if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)
  }
)

cat("Model name repeated correctly:",
    all(epa$model == epa$model_again, na.rm = TRUE), "\n")
cat("Car lines:", nrow(cars),
    "| maker header lines:", sum(is_maker), "\n")
print(
  cars[, c("maker", "model", "class", "pass1", "lugg1",
           "pass2", "lugg2", "max_volume")],
  row.names = FALSE
)

size_names <- c(
  "two-seater", "minicompact", "subcompact", "compact",
  "mid-size", "large", "small wagon", "mid-size wagon", "large wagon"
)
vc <- cars[!is.na(cars$max_volume), ]
class_codes <- sort(unique(vc$class))

vol_by_class <- data.frame(
  class = class_codes,
  size_class = size_names[class_codes],
  models = as.integer(table(factor(vc$class, levels = class_codes))),
  min_volume = as.numeric(tapply(vc$max_volume, vc$class, min)),
  max_volume = as.numeric(tapply(vc$max_volume, vc$class, max))
)
cat("\nEPA size class and interior volume:\n")
print(vol_by_class, row.names = FALSE)

# (c) challenge.csv: column type changes after the first 1000 rows
f_ch <- readr_example("challenge.csv")
first1000 <- read.csv(f_ch, nrows = 1000, colClasses = "character")
guess <- vapply(first1000, readr::guess_parser, character(1))

cat("\n(c) challenge.csv: types guessed from first 1000 rows:\n")
print(guess)

bad <- suppressWarnings(
  read_csv(f_ch, col_types = cols(x = col_double(), y = col_logical()),
           show_col_types = FALSE)
)
cat("Parsing problems with guessed types:", nrow(problems(bad)), "\n")
print(head(as.data.frame(problems(bad)), 3))
cat("Non-missing y values after incorrect read:",
    sum(!is.na(bad$y)), "of", nrow(bad), "\n")

good <- read_csv(
  f_ch,
  col_types = cols(x = col_double(), y = col_date()),
  show_col_types = FALSE
)
cat("Fix 1 (readr): problems =", nrow(problems(good)),
    "| non-missing y =", sum(!is.na(good$y)), "\n")

# Base R alternative: read as character, then convert explicitly
ch <- read.table(
  f_ch, header = TRUE, sep = ",",
  colClasses = "character",
  na.strings = "NA",
  stringsAsFactors = FALSE
)
ch$x <- as.numeric(ch$x)
ch$y <- as.Date(ch$y, format = "%Y-%m-%d")

cat("Fix 2 (base R):\n")
str(ch)
cat("Both fixes agree:",
    isTRUE(all.equal(as.data.frame(good), ch, check.attributes = FALSE)),
    "\n")

# (d) Read and parse a web-server log
log_lines <- readLines(readr_example("example.log"))
pat <- '^(\\S+) \\S+ (\\S+) \\[([^]]+)\\] "(\\S+) (\\S+) [^"]*" (\\d{3}) (\\d+)$'
matches <- regmatches(log_lines, regexec(pat, log_lines))

parsed_rows <- lapply(matches, function(x) {
  if (length(x) == 8) x[-1] else rep(NA_character_, 7)
})
web_log <- as.data.frame(do.call(rbind, parsed_rows),
                         stringsAsFactors = FALSE)
names(web_log) <- c("ip", "user", "time", "method",
                    "path", "status", "bytes")

web_log$time <- as.POSIXct(
  web_log$time,
  format = "%d/%b/%Y:%H:%M:%S %z",
  tz = "UTC"
)
web_log$status <- as.integer(web_log$status)
web_log$bytes <- as.integer(web_log$bytes)

cat("\n(d) Parsed web-server log:\n")
print(web_log)

# ---- Step 2: Flatten nested Star Wars lists ----
cat("\n[2] Star Wars data:\n")
cat("People:", length(sw_people),
    "| fields per person:", length(sw_people[[1]]),
    "| planets:", length(sw_planets), "\n")

cat("Field lengths for the first person:\n")
print(lengths(sw_people[[1]]))

to_num <- function(s) {
  s[s %in% c("unknown", "n/a", "none", "")] <- NA
  as.numeric(gsub(",", "", s))
}

field <- function(lst, name) {
  vapply(lst, function(p) as.character(p[[name]]), character(1))
}

people <- data.frame(
  name = field(sw_people, "name"),
  height = to_num(field(sw_people, "height")),
  mass = to_num(field(sw_people, "mass")),
  gender = field(sw_people, "gender"),
  homeworld = field(sw_people, "homeworld"),
  n_films = vapply(sw_people, function(p) length(p$films), integer(1)),
  n_vehicles = vapply(sw_people, function(p) length(p$vehicles), integer(1)),
  stringsAsFactors = FALSE
)

jabba_row <- which(people$name == "Jabba Desilijic Tiure")
if (length(jabba_row) > 0) {
  cat("Jabba's mass:", sw_people[[jabba_row]]$mass,
      "->", people$mass[jabba_row], "\n")
}
cat("Unknown or missing masses:", sum(is.na(people$mass)), "\n")

planet_rows <- lapply(sw_planets, function(p) {
  data.frame(
    planet = p$name,
    planet_url = p$url,
    climate = p$climate,
    population = to_num(p$population),
    diameter = to_num(p$diameter),
    n_residents = length(p$residents),
    stringsAsFactors = FALSE
  )
})
planets <- do.call(rbind, planet_rows)
cat("Planets converted to data frame:", nrow(planets), "rows\n")

bmi <- mapply(
  function(h, m) {
    if (is.na(h) || is.na(m) || h == 0) NA_real_
    else m / (h / 100)^2
  },
  people$height, people$mass
)
people$bmi <- round(bmi, 1)

cat("Three highest BMI values:\n")
print(
  head(people[order(people$bmi, decreasing = TRUE, na.last = NA),
              c("name", "height", "mass", "bmi")], 3),
  row.names = FALSE
)

# ---- Step 3: Merge, summarise and reshape ----
sw <- merge(
  people, planets,
  by.x = "homeworld", by.y = "planet_url",
  all.x = TRUE
)
sw$homeworld <- NULL

cat("\n[3] Merged people and home planets:",
    nrow(sw), "rows and", ncol(sw), "columns\n")
print(
  head(sw[order(sw$name),
          c("name", "planet", "climate", "height", "mass")], 5),
  row.names = FALSE
)

cat("\nPeople per home planet (top 5):\n")
print(head(sort(table(sw$planet), decreasing = TRUE), 5))

cat("\nMean height and mass by gender:\n")
print(
  aggregate(
    cbind(height, mass) ~ gender,
    data = sw,
    FUN = function(v) round(mean(v, na.rm = TRUE), 1)
  )
)

cat("\nTallest person on each busy planet:\n")
planet_counts <- table(sw$planet)
busy <- names(planet_counts[planet_counts >= 3])
busy_data <- sw[sw$planet %in% busy & !is.na(sw$height), ]

if (nrow(busy_data) > 0) {
  tallest <- do.call(
    rbind,
    lapply(split(busy_data, busy_data$planet), function(d) {
      d[which.max(d$height), c("planet", "name", "height")]
    })
  )
  print(tallest, row.names = FALSE)
}

long <- reshape(
  people[1:3, c("name", "height", "mass", "bmi")],
  direction = "long",
  varying = c("height", "mass", "bmi"),
  v.names = "value",
  timevar = "measure",
  times = c("height", "mass", "bmi"),
  idvar = "name"
)
cat("\nLong format:\n")
print(long[order(long$name, long$measure), ], row.names = FALSE)

wide <- reshape(long, direction = "wide",
                idvar = "name", timevar = "measure")
cat("\nWide format:\n")
print(wide, row.names = FALSE)

# ---- Step 4: Create an S3 class for data quality reports ----
new_dqreport <- function(x = list()) {
  stopifnot(is.list(x))
  structure(x, class = "dqreport")
}

validate_dqreport <- function(r) {
  required <- c("dataset", "n_rows", "columns", "duplicate_rows")
  if (!all(required %in% names(r))) {
    stop("dqreport needs: ", paste(required, collapse = ", "))
  }
  if (!is.data.frame(r$columns) || !is.numeric(r$n_rows) ||
      length(r$n_rows) != 1 || is.na(r$n_rows) || r$n_rows < 0) {
    stop("Invalid dqreport")
  }
  if (!"pct_missing" %in% names(r$columns)) {
    stop("columns must contain pct_missing")
  }
  pm <- r$columns$pct_missing
  if (any(is.na(pm)) || any(pm < 0 | pm > 100)) {
    stop("pct_missing must be between 0 and 100")
  }
  r
}

dq <- function(x, ...) UseMethod("dq")

dq.default <- function(x, ...) {
  stop("dq() needs a data frame, not a ", class(x)[1])
}

dq.data.frame <- function(x, name = deparse(substitute(x)), ...) {
  cols <- data.frame(
    column = names(x),
    type = vapply(x, function(v) class(v)[1], character(1)),
    n_missing = vapply(x, function(v) sum(is.na(v)), integer(1)),
    n_unique = vapply(x, function(v) length(unique(v)), integer(1)),
    stringsAsFactors = FALSE
  )

  cols$pct_missing <- round(
    100 * cols$n_missing / max(nrow(x), 1), 1
  )

  validate_dqreport(
    new_dqreport(list(
      dataset = name,
      n_rows = nrow(x),
      columns = cols,
      duplicate_rows = sum(duplicated(x))
    ))
  )
}

print.dqreport <- function(x, ...) {
  cat(sprintf(
    "<dqreport> %s: %d rows x %d columns, %d duplicate rows, %.1f%% cells missing\n",
    x$dataset, x$n_rows, nrow(x$columns), x$duplicate_rows,
    100 * sum(x$columns$n_missing) /
      max(x$n_rows * nrow(x$columns), 1)
  ))
  invisible(x)
}

summary.dqreport <- function(object, ...) {
  cat("Data quality summary for", object$dataset, "\n")
  print(object$columns, row.names = FALSE)

  if (nrow(object$columns) > 0) {
    worst <- object$columns[
      which.max(object$columns$pct_missing), , drop = FALSE
    ]
    cat("Column with most missing values:",
        worst$column,
        sprintf("(%.1f%%)\n", worst$pct_missing))
  }
  invisible(object)
}

plot.dqreport <- function(x, ...) {
  pm <- setNames(x$columns$pct_missing, x$columns$column)
  if (length(pm) == 0) {
    plot.new()
    title("No columns to display")
    return(invisible(x))
  }

  barplot(
    pm, las = 2,
    col = ifelse(pm > 20, "firebrick",
                 ifelse(pm > 0, "orange", "grey70")),
    ylab = "% missing",
    ylim = c(0, 100),
    main = paste("Missing values -", x$dataset),
    ...
  )
  abline(h = 20, lty = 2)
  invisible(x)
}

cat("\n[4] S3 data quality reports:\n")
datasets <- list(
  fwf_sample = fwf,
  epa78 = cars,
  challenge = ch,
  web_log = web_log,
  sw_people = people,
  sw_planets = planets,
  sw_merged = sw
)

reports <- Map(
  function(d, n) dq(d, name = n),
  datasets, names(datasets)
)
invisible(lapply(reports, print))

cat("\nSummary of merged Star Wars dataset:\n")
summary(reports$sw_merged)

cat("\nS3 class:",
    class(reports$sw_merged),
    "| methods:",
    paste(c("print", "summary", "plot"), collapse = ", "),
    "\n")

res <- tryCatch(dq(1:10), error = function(e) conditionMessage(e))
cat("Default method test:", res, "\n")

res <- tryCatch(
  validate_dqreport(new_dqreport(list(dataset = "x"))),
  error = function(e) conditionMessage(e)
)
cat("Validator test:", res, "\n")

# Display two missing-value plots
old_par <- par(no.readonly = TRUE)
par(mfrow = c(1, 2), mar = c(7, 4, 3, 1))
plot(reports$sw_merged)
plot(reports$epa78)
par(old_par)

# ---- Step 5: Compare RDS and CSV ----
big <- sw[rep(seq_len(nrow(sw)), 200), ]

csv_file <- "output/exp11_sw_merged.csv"
rds_file <- "output/exp11_sw_merged.rds"

write.csv(big, csv_file, row.names = FALSE)
saveRDS(big, rds_file)

t_csv <- system.time(
  for (i in 1:10) back_csv <- read.csv(csv_file)
)["elapsed"] / 10

t_rds <- system.time(
  for (i in 1:10) back_rds <- readRDS(rds_file)
)["elapsed"] / 10

cmp <- data.frame(
  format = c("CSV", "RDS"),
  size_KB = round(file.size(c(csv_file, rds_file)) / 1024, 1),
  load_ms = round(1000 * c(t_csv, t_rds), 1),
  types_kept = c(
    identical(sapply(back_csv, class), sapply(big, class)),
    identical(back_rds, big)
  )
)

cat("\n[5] Saving", nrow(big), "rows:\n")
print(cmp, row.names = FALSE)

saveRDS(reports, "output/exp11_dqreports.rds")
again <- readRDS("output/exp11_dqreports.rds")

cat("Reports reloaded with readRDS. Class:",
    class(again$epa78), "\n")
print(again$epa78)

cat("\nExperiment 11 completed successfully.\n")
