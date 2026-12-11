library(data.table)
library(ggplot2)

# Locate the candidate returns and statewide totals from either entry point.
input_files <- c("county_candidate_votes_2022_2026.csv", "statewide_reconciliation.csv")
source_path <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
script_arg <- grep("^--file=", commandArgs(), value = TRUE)
if (is.null(source_path) && length(script_arg)) {
  source_path <- sub("^--file=", "", script_arg[1])
}
source_dir <- if (isTRUE(getOption("texas.vote.report"))) {
  getwd()
} else if (is.null(source_path)) {
  "."
} else {
  dirname(source_path)
}
data_dirs <- unique(c(
  Sys.getenv("TEXAS_VOTE_DATA_DIR", unset = NA_character_),
  file.path(source_dir, "data"), source_dir, "data", ".", ".."
))
data_dirs <- data_dirs[!is.na(data_dirs) & nzchar(data_dirs)]
has_inputs <- vapply(data_dirs, function(path) {
  all(file.exists(file.path(path, input_files)))
}, logical(1))
if (!any(has_inputs)) {
  stop("Put both project CSV files in the data folder or set TEXAS_VOTE_DATA_DIR.")
}
data_dir <- data_dirs[which(has_inputs)[1]]
# Load the candidate-level returns used for the analysis.
candidates <- fread(file.path(data_dir, input_files[1]))

# Standardize the county, office, candidate, and party labels.
candidates[, `:=`(
  county = trimws(county),
  office = trimws(office),
  candidate = trimws(candidate),
  party = toupper(trimws(party))
)]

# Check for duplicate candidate records, invalid votes, and complete county coverage.
duplicates <- candidates[
  , .N, by = .(year, office, county, candidate, party)
][N > 1L]

coverage <- candidates[
  , .(counties = uniqueN(county)), by = .(year, office)
]

stopifnot(
  !anyNA(candidates),
  all(nzchar(candidates$county)),
  all(nzchar(candidates$candidate)),
  all(candidates$votes >= 0),
  nrow(duplicates) == 0L,
  nrow(coverage) == 14L,
  all(coverage$counties == 254L)
)

# Aggregate Democratic, Republican, and other votes by year, office, and county.
county_votes <- candidates[, .(
  dem_votes = sum(votes[party == "D"]),
  rep_votes = sum(votes[party == "R"]),
  other_votes = sum(votes[!(party %in% c("D", "R"))]),
  total_votes = sum(votes)
), by = .(year, office, county)]

# Reconcile county vote totals with the published statewide totals.
published <- fread(file.path(data_dir, input_files[2]))

expected <- published[party == "ALL", .(
  year, office, published_total = published_statewide_votes
)]

actual <- county_votes[
  , .(computed_total = sum(total_votes)), by = .(year, office)
]

check <- merge(actual, expected, by = c("year", "office"), all = TRUE)
check[, difference := computed_total - published_total]

stopifnot(
  nrow(county_votes) == 3556L,
  nrow(check) == 14L,
  !anyNA(check),
  all(check$difference == 0)
)

# Calculate two-party vote totals, Democratic vote shares, and vote margins.
county_votes[, two_party_votes := dem_votes + rep_votes]
stopifnot(all(county_votes$two_party_votes > 0))

county_votes[, `:=`(
  dem_share = dem_votes / two_party_votes,
  margin = dem_votes - rep_votes
)]

# Pair both election years within each county and office to measure the change in margin.
paired <- dcast(
  county_votes,
  office + county ~ year,
  value.var = c("two_party_votes", "dem_share", "margin")
)

stopifnot(nrow(paired) == 1778L, !anyNA(paired))

paired[, margin_change := margin_2026 - margin_2022]

# Decompose the county margin change into vote-share and vote-volume contributions.
paired[, `:=`(
  share_effect = (two_party_votes_2022 + two_party_votes_2026) *
    (dem_share_2026 - dem_share_2022),
  volume_effect = (dem_share_2022 + dem_share_2026 - 1) *
    (two_party_votes_2026 - two_party_votes_2022)
)]

paired[, difference := margin_change - share_effect - volume_effect]

stopifnot(max(abs(paired$difference)) < 1e-6)

# Sum the county contributions statewide for each of the seven offices.
statewide <- paired[, .(
  margin_change = sum(margin_change),
  share_effect = round(sum(share_effect)),
  volume_effect = round(sum(volume_effect))
), by = office]

setorder(statewide, -margin_change)

# Plot the two contributions for the ten counties with the largest absolute gubernatorial margin changes.
top_counties <- paired[office == "governor"][
  order(-abs(margin_change), county)
][1:10]

plot_data <- melt(
  top_counties,
  id.vars = c("county", "margin_change"),
  measure.vars = c("share_effect", "volume_effect"),
  variable.name = "component",
  value.name = "votes"
)

plot_data[, component := factor(
  component,
  levels = c("share_effect", "volume_effect"),
  labels = c("Vote share", "Vote volume")
)]

p <- ggplot(
  plot_data,
  aes(x = reorder(county, margin_change), y = votes, fill = component)
) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0, color = "grey50") +
  coord_flip() +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    title = "County contributions to the Texas governor vote shift",
    subtitle = "Ten counties with the largest absolute margin changes, 2022 to 2026",
    x = NULL,
    y = "Contribution to change in Democratic minus Republican votes",
    fill = NULL
  ) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")

# Compare county rankings by net vote-margin change and by vote-share change in percentage points.
governor_ranks <- paired[office == "governor", .(
  county,
  margin_change,
  share_change_pp = 100 * (dem_share_2026 - dem_share_2022),
  two_party_votes_2022,
  two_party_votes_2026
)]

governor_ranks[, `:=`(
  margin_rank = frank(-margin_change, ties.method = "min"),
  share_rank = frank(-share_change_pp, ties.method = "min")
)]

governor_ranks[, rank_gap := abs(margin_rank - share_rank)]

margin_top <- governor_ranks[order(-margin_change, county)][1:10]
share_top <- governor_ranks[order(-share_change_pp, county)][1:10]

rank_examples <- governor_ranks[
  county %in% union(margin_top$county, share_top$county)
][order(-rank_gap, county)][1:5]

# Compare the gubernatorial share shift with the equally weighted mean shift in the other six races within each county.
office_comparison <- paired[, .(
  county,
  office,
  share_change_pp = 100 * (dem_share_2026 - dem_share_2022)
)]

governor_change <- office_comparison[office == "governor", .(
  county,
  governor_change_pp = share_change_pp
)]

other_changes <- office_comparison[office != "governor", .(
  other_mean_pp = mean(share_change_pp),
  n_offices = .N
), by = county]

comparison <- merge(governor_change, other_changes, by = "county")

stopifnot(nrow(comparison) == 254L, all(comparison$n_offices == 6L))

comparison[, gap_pp := governor_change_pp - other_mean_pp]

# Recalculate the statewide shift after excluding the counties with the largest positive contributions.
governor_sorted <- paired[office == "governor"][
  order(-margin_change, county)
]

concentration <- rbindlist(lapply(c(0L, 1L, 5L, 10L), function(k) {
  remaining <- governor_sorted[seq.int(k + 1L, nrow(governor_sorted))]

  remaining[, .(
    excluded_top_counties = k,
    counties_remaining = .N,
    net_margin_change = sum(margin_change),
    share_effect = round(sum(share_effect)),
    volume_effect = round(sum(volume_effect))
  )]
}))

# Plot the within-county comparison and highlight four counties with large gubernatorial vote-margin shifts.
highlight <- comparison[
  county %in% c("Dallas", "Harris", "Tarrant", "Travis")
]

p_comparison <- ggplot(
  comparison,
  aes(x = other_mean_pp, y = governor_change_pp)
) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              color = "grey45") +
  geom_point(color = "steelblue", alpha = 0.55, size = 1.8) +
  geom_point(data = highlight, color = "firebrick", size = 2.7) +
  geom_text(data = highlight, aes(label = county),
            color = "firebrick",
            nudge_x = ifelse(highlight$county == "Harris", 1,
                             ifelse(highlight$county == "Tarrant", -1, 0)),
            nudge_y = ifelse(highlight$county == "Harris", 0.15, -0.55),
            size = 3, check_overlap = FALSE) +
  coord_equal() +
  labs(
    title = "Democratic vote-share shifts across Texas counties",
    subtitle = "Governor versus the average of six other statewide races, 2022 to 2026",
    x = "Average change in the other six races (percentage points)",
    y = "Change in the governor's race (percentage points)",
    caption = "Each point is one county. The dashed line marks equal changes."
  ) +
  theme_minimal(base_size = 11)

# Group gubernatorial counties by which party led in each election.
governor <- paired[office == "governor"]
governor[, lead_group := fcase(
  margin_2022 == 0 | margin_2026 == 0, "Tied in either year",
  margin_2022 > 0 & margin_2026 > 0, "Democratic both years",
  margin_2022 < 0 & margin_2026 < 0, "Republican both years",
  margin_2022 < 0 & margin_2026 > 0, "Republican to Democratic",
  default = "Democratic to Republican"
)]

governor_summary <- governor[, .(
  margin_2022 = sum(margin_2022),
  margin_2026 = sum(margin_2026),
  margin_change = sum(margin_change),
  share_effect = sum(share_effect),
  volume_effect = sum(volume_effect)
)]

lead_summary <- governor[, .(
  counties = .N,
  net_margin_change = sum(margin_change),
  share_effect = round(sum(share_effect)),
  volume_effect = round(sum(volume_effect))
), by = lead_group][order(-net_margin_change)]

lead_summary[, pct_of_statewide_net_shift :=
  round(100 * net_margin_change / governor_summary$margin_change, 1)]

comparison_summary <- comparison[, .(
  counties = .N,
  governor_above = sum(gap_pp > 0),
  governor_below = sum(gap_pp < 0),
  tied = sum(gap_pp == 0),
  median_gap_pp = median(gap_pp)
)]

stopifnot(
  sum(lead_summary$counties) == nrow(governor),
  sum(lead_summary$net_margin_change) == governor_summary$margin_change
)

# Fit a descriptive county benchmark and repeat it without the top contributors.
county_model <- lm(governor_change_pp ~ other_mean_pp, data = comparison)
remaining_counties <- comparison[!county %in% governor_sorted$county[1:10]]
county_model_reduced <- lm(governor_change_pp ~ other_mean_pp,
                           data = remaining_counties)

summarize_fit <- function(fit, sample_label) {
  data.table(sample = sample_label, counties = nobs(fit),
             intercept = unname(coef(fit)[1]), slope = unname(coef(fit)[2]),
             r_squared = summary(fit)$r.squared)
}
model_summary <- rbind(
  summarize_fit(county_model, "All counties"),
  summarize_fit(county_model_reduced, "Excluding top 10 contributors")
)
comparison[, fitted_pp := predict(county_model, newdata = comparison)]

p_comparison <- p_comparison +
  geom_abline(intercept = model_summary$intercept[1], slope = model_summary$slope[1],
              color = "#156084", linewidth = 0.7)

# Rebuild the input CSVs in a temporary folder and compare them with the saved inputs.
audit_raw_inputs <- function(raw_dir, extractor) {
  raw_dir <- normalizePath(raw_dir, mustWork = TRUE)
  extractor <- normalizePath(extractor, mustWork = TRUE)
  python <- Sys.which(c("py", "python", "python3"))
  python <- unname(python[nzchar(python)])
  if (!length(python)) {
    stop("Raw extraction needs Python with PyMuPDF installed.")
  }

  staging <- tempfile("texas-returns-")
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  dir.create(file.path(staging, "raw"))
  raw_files <- c(
    paste0("2022-", sort(unique(candidates$office)), ".html"),
    "texas-2026-county-canvass.pdf"
  )
  paths <- file.path(raw_dir, raw_files)
  if (!all(file.exists(paths))) {
    stop("Missing raw inputs: ", paste(raw_files[!file.exists(paths)], collapse = ", "))
  }
  stopifnot(all(file.copy(paths, file.path(staging, "raw"))))

  old_project_path <- Sys.getenv("TX_PROJECT_DESKTOP", unset = NA_character_)
  on.exit({
    if (is.na(old_project_path)) {
      Sys.unsetenv("TX_PROJECT_DESKTOP")
    } else {
      Sys.setenv(TX_PROJECT_DESKTOP = old_project_path)
    }
  }, add = TRUE)
  Sys.setenv(TX_PROJECT_DESKTOP = normalizePath(staging))
  extractor_log <- system2(
    python[1], shQuote(extractor), stdout = TRUE, stderr = TRUE
  )
  if (!is.null(attr(extractor_log, "status"))) {
    stop("Raw extraction failed:\n", paste(extractor_log, collapse = "\n"))
  }

  rbindlist(lapply(input_files, function(input_file) {
    saved <- fread(file.path(data_dir, input_file))
    rebuilt <- fread(file.path(staging, input_file))
    same_columns <- identical(names(saved), names(rebuilt))
    matches <- same_columns && isTRUE(all.equal(
      setorderv(saved, names(saved)), setorderv(rebuilt, names(rebuilt)),
      check.attributes = FALSE
    ))
    data.table(file = input_file, saved_rows = nrow(saved),
               rebuilt_rows = nrow(rebuilt), matches = matches)
  }))
}

# Check each candidate against the published candidate totals.
actual_candidate_totals <- candidates[, .(
  county_rows = .N,
  counties_observed = uniqueN(county),
  calculated_votes = sum(votes)
), by = .(year, office, candidate, party)]

expected_candidate_totals <- published[party != "ALL", .(
  year, office, candidate = trimws(candidate_or_total),
  party = toupper(trimws(party)),
  counties_published = counties,
  published_votes = published_statewide_votes
)]

candidate_key <- c("year", "office", "candidate", "party")
stopifnot(
  !anyDuplicated(actual_candidate_totals, by = candidate_key),
  !anyDuplicated(expected_candidate_totals, by = candidate_key)
)

candidate_audit <- merge(
  actual_candidate_totals, expected_candidate_totals,
  by = candidate_key, all = TRUE
)
candidate_audit[, vote_difference := calculated_votes - published_votes]
candidate_audit[, county_difference := counties_observed - counties_published]
setorder(candidate_audit, year, office, party, candidate)

if (anyNA(candidate_audit) ||
    any(candidate_audit$vote_difference != 0) ||
    any(candidate_audit$county_difference != 0)) {
  print(candidate_audit[
    is.na(vote_difference) | is.na(county_difference) |
      vote_difference != 0 | county_difference != 0
  ])
  stop("Candidate-level statewide totals did not reconcile.")
}

candidate_audit_summary <- candidate_audit[, .(
  candidate_records = .N,
  counties_per_candidate_min = min(counties_observed),
  counties_per_candidate_max = max(counties_observed),
  max_absolute_vote_difference = max(abs(vote_difference))
), by = .(year, office)]

# Compare the statewide Democratic share under both denominators.
statewide_returns <- county_votes[, .(
  democratic_votes = sum(dem_votes),
  republican_votes = sum(rep_votes),
  other_votes = sum(other_votes),
  two_party_total = sum(two_party_votes),
  all_party_total = sum(total_votes)
), by = .(year, office)]

statewide_returns[, two_party_share_pct := 100 * democratic_votes / two_party_total]
statewide_returns[, all_party_share_pct := 100 * democratic_votes / all_party_total]
statewide_returns[, other_share_pct := 100 * other_votes / all_party_total]

all_party_pairs <- dcast(
  county_votes[, .(office, county, year, all_party_share = dem_votes / total_votes)],
  office + county ~ year, value.var = "all_party_share"
)
all_party_pairs[, all_party_change_pp := 100 * (get("2026") - get("2022"))]
all_party_pairs[, c("2022", "2026") := NULL]

county_denominators <- merge(
  office_comparison, all_party_pairs,
  by = c("office", "county"), all = TRUE
)
stopifnot(nrow(county_denominators) == nrow(paired), !anyNA(county_denominators))

county_denominators[, denominator_gap_pp := all_party_change_pp - share_change_pp]
county_denominators[, two_party_rank := frank(-share_change_pp, ties.method = "min"),
                    by = office]
county_denominators[, all_party_rank := frank(-all_party_change_pp, ties.method = "min"),
                    by = office]
county_denominators[, absolute_rank_change := abs(two_party_rank - all_party_rank)]

denominator_summary <- county_denominators[, .(
  counties = .N,
  median_two_party_change_pp = median(share_change_pp),
  median_all_party_change_pp = median(all_party_change_pp),
  median_absolute_gap_pp = median(abs(denominator_gap_pp)),
  largest_absolute_gap_pp = max(abs(denominator_gap_pp)),
  direction_changes = sum(sign(share_change_pp) != sign(all_party_change_pp)),
  rank_correlation = cor(two_party_rank, all_party_rank, method = "spearman")
), by = office]

denominator_rank_examples <- county_denominators[office == "governor"][
  order(-absolute_rank_change, county)
][1:10]

# Rebuild the county benchmark for each denominator and each set of comparison races.
build_benchmark <- function(shifts, change_col, omitted_office = NA_character_) {
  governor_shifts <- shifts[office == "governor", .(
    county, governor_change_pp = get(change_col)
  )]
  other_shifts <- shifts[office != "governor"]
  if (!is.na(omitted_office)) {
    other_shifts <- other_shifts[office != omitted_office]
  }

  other_average <- other_shifts[, .(
    other_mean_pp = mean(get(change_col)),
    comparison_races = uniqueN(office)
  ), by = county]

  by_county <- merge(governor_shifts, other_average, by = "county", all = TRUE)
  expected_races <- uniqueN(other_shifts$office)
  stopifnot(
    nrow(by_county) == uniqueN(governor_shifts$county),
    !anyNA(by_county),
    all(by_county$comparison_races == expected_races)
  )
  by_county[, gap_pp := governor_change_pp - other_mean_pp]
  by_county
}

benchmark_metrics <- function(benchmark, label) {
  fit <- lm(governor_change_pp ~ other_mean_pp, data = benchmark)
  metrics <- summarize_fit(fit, label)
  metrics[, comparison_races := unique(benchmark$comparison_races)]
  metrics[, governor_above := sum(benchmark$gap_pp > 0)]
  metrics[, governor_below := sum(benchmark$gap_pp < 0)]
  metrics[, tied := sum(benchmark$gap_pp == 0)]
  metrics[, median_gap_pp := median(benchmark$gap_pp)]
  metrics
}

other_offices <- sort(unique(office_comparison[office != "governor", office]))
stopifnot(length(other_offices) == 6L)

two_party_benchmark <- build_benchmark(county_denominators, "share_change_pp")
all_party_benchmark <- build_benchmark(county_denominators, "all_party_change_pp")

benchmark_baseline <- benchmark_metrics(two_party_benchmark, "All six comparison races")
stopifnot(
  isTRUE(all.equal(benchmark_baseline$slope, model_summary$slope[1])),
  benchmark_baseline$governor_above == comparison_summary$governor_above
)

leave_one_office_out <- rbindlist(lapply(other_offices, function(office_to_omit) {
  benchmark <- build_benchmark(
    county_denominators,
    change_col = "share_change_pp",
    omitted_office = office_to_omit
  )
  benchmark_metrics(benchmark, office_to_omit)
}))
setnames(leave_one_office_out, "sample", "omitted_office")
leave_one_office_out[, slope_change := slope - benchmark_baseline$slope]
leave_one_office_out[, gap_change_pp := median_gap_pp - benchmark_baseline$median_gap_pp]
leave_one_office_out[, count_change := governor_above - benchmark_baseline$governor_above]

benchmark_by_denominator <- rbind(
  benchmark_metrics(two_party_benchmark, "Two-party votes"),
  benchmark_metrics(all_party_benchmark, "All candidate votes")
)
denominator_switches <- merge(
  two_party_benchmark[, .(county, two_party_gap_pp = gap_pp)],
  all_party_benchmark[, .(county, all_party_gap_pp = gap_pp)],
  by = "county"
)
denominator_switches[, comparison_direction_changed :=
                       sign(two_party_gap_pp) != sign(all_party_gap_pp)]

# Track which counties stay above the benchmark across all six reduced comparisons.
county_office_sensitivity <- rbindlist(lapply(other_offices, function(office_to_omit) {
  reduced <- build_benchmark(county_denominators, "share_change_pp", office_to_omit)
  reduced[, omitted_office := office_to_omit]
  reduced
}))

county_office_stability <- county_office_sensitivity[, .(
  comparisons = .N,
  smallest_gap_pp = min(gap_pp),
  largest_gap_pp = max(gap_pp),
  comparisons_above = sum(gap_pp > 0),
  comparisons_below = sum(gap_pp < 0)
), by = county]

county_office_stability <- merge(
  county_office_stability,
  two_party_benchmark[, .(county, baseline_gap_pp = gap_pp)],
  by = "county"
)
stopifnot(
  nrow(county_office_stability) == nrow(two_party_benchmark),
  all(county_office_stability$comparisons == length(other_offices))
)

county_office_stability[, stability := fcase(
  comparisons_above == comparisons, "Above benchmark in every reduced comparison",
  comparisons_below == comparisons, "Below benchmark in every reduced comparison",
  default = "Direction varies or ties"
)]
office_stability_summary <- county_office_stability[, .(
  counties = .N,
  median_baseline_gap_pp = median(baseline_gap_pp)
), by = stability][order(-counties)]

stopifnot(sum(office_stability_summary$counties) == nrow(comparison))
# Diagnose counties that have the greatest influence on the fitted line.
regression_diagnostics <- comparison[, .(
  county, governor_change_pp, other_mean_pp
)]
regression_diagnostics[, fitted_pp := fitted(county_model)]
regression_diagnostics[, residual_pp := residuals(county_model)]
regression_diagnostics[, standardized_residual := rstandard(county_model)]
regression_diagnostics[, leverage := hatvalues(county_model)]
regression_diagnostics[, cooks_distance := cooks.distance(county_model)]
regression_diagnostics[, slope_dfbetas := dfbetas(county_model)[, "other_mean_pp"]]

diagnostic_guide <- 4 / nobs(county_model)
regression_diagnostics[, above_cooks_guide := cooks_distance > diagnostic_guide]
setorder(regression_diagnostics, -cooks_distance, county)

top_influence <- regression_diagnostics[1:10, county]
top_vote_contributors <- governor_sorted[1:10, county]
influence_overlap <- intersect(top_influence, top_vote_contributors)

refit_without_counties <- function(counties, label) {
  subset <- comparison[!county %in% counties]
  fit <- lm(governor_change_pp ~ other_mean_pp, data = subset)
  summarize_fit(fit, label)
}
influence_refits <- rbind(
  copy(model_summary),
  refit_without_counties(top_influence[1], "Excluding top Cook's distance"),
  refit_without_counties(top_influence[1:5], "Excluding top 5 Cook's distances"),
  refit_without_counties(top_influence, "Excluding top 10 Cook's distances"),
  refit_without_counties(
    regression_diagnostics[above_cooks_guide == TRUE, county],
    "Excluding counties above the 4/n guide"
  )
)
influence_refits[, slope_change := slope - model_summary$slope[1]]

top_influence_plot <- ggplot(
  regression_diagnostics[1:10],
  aes(x = reorder(county, cooks_distance), y = cooks_distance)
) +
  geom_col(fill = "#156084", width = 0.63) +
  geom_hline(yintercept = diagnostic_guide, linetype = "dashed", colour = "grey35") +
  coord_flip() +
  labs(x = NULL, y = "Cook's distance",
       title = "Counties with the highest influence on the fitted model",
       subtitle = "Dashed line shows the 4/n diagnostic guide") +
  theme_minimal(base_size = 11)

# Rebuild the inputs automatically when the raw files and extractor are alongside the script.
cli_args <- commandArgs(trailingOnly = TRUE)
raw_arg <- grep("^--raw-dir=", cli_args, value = TRUE)
raw_dir_override <- if (length(raw_arg)) {
  sub("^--raw-dir=", "", raw_arg[1])
} else {
  Sys.getenv("TEXAS_VOTE_RAW_DIR")
}
if (!nzchar(raw_dir_override) &&
    dir.exists(file.path(source_dir, "raw")) &&
    file.exists(file.path(source_dir, "extract_returns.py"))) {
  raw_dir_override <- file.path(source_dir, "raw")
}
raw_audit <- NULL
if (nzchar(raw_dir_override)) {
  raw_audit <- audit_raw_inputs(
    raw_dir_override, file.path(source_dir, "extract_returns.py")
  )
  print(raw_audit)
  stopifnot(all(raw_audit$matches))
}

# Export tables and plots into a folder beside the script.
output_dir <- file.path(source_dir, "expanded-results")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

result_tables <- list(
  candidate_audit = candidate_audit,
  candidate_audit_summary = candidate_audit_summary,
  statewide_audit = check,
  statewide_returns = statewide_returns,
  statewide_margin_decomposition = statewide,
  top_county_components = top_counties,
  county_rank_examples = rank_examples,
  governor_exclusion_checks = concentration,
  governor_lead_groups = lead_summary,
  county_benchmark = comparison,
  leave_one_office_out = leave_one_office_out,
  county_denominator_comparison = county_denominators,
  county_office_stability = county_office_stability,
  office_stability_summary = office_stability_summary,
  denominator_by_office = denominator_summary,
  denominator_rank_examples = denominator_rank_examples,
  benchmark_by_denominator = benchmark_by_denominator,
  county_denominator_direction = denominator_switches,
  regression_diagnostics = regression_diagnostics,
  influence_refits = influence_refits
)
if (!is.null(raw_audit)) {
  result_tables$raw_inputs_audit <- raw_audit
}

for (table_name in names(result_tables)) {
  output_file <- file.path(output_dir, paste0(table_name, ".csv"))
  fwrite(result_tables[[table_name]], output_file)
}

ggsave(file.path(output_dir, "governor_county_decomposition.png"),
       plot = p, width = 8, height = 4.6, dpi = 300)
ggsave(file.path(output_dir, "county_cross_office_comparison.png"),
       plot = p_comparison, width = 6.4, height = 5.3, dpi = 300)
ggsave(file.path(output_dir, "county_model_influence.png"),
       plot = top_influence_plot, width = 7, height = 4.4, dpi = 300)

# Print a short results summary for the console.
cat("\nStatewide gubernatorial result\n")
print(governor_summary)
cat("\nCandidate totals checked:", nrow(candidate_audit), "\n")
cat("\nBaseline cross-office comparison\n")
print(benchmark_baseline)
cat("\nCross-office comparison after omitting one race at a time\n")
print(leave_one_office_out)
cat("\nStability of county comparisons relative to the benchmark\n")
print(office_stability_summary)
cat("\nCross-office comparison by vote denominator\n")
print(benchmark_by_denominator)
cat("\nInfluence sensitivity\n")
print(influence_refits)
cat("\nCounties in both top-ten lists:", length(influence_overlap), "\n")
cat("\nResults folder:", normalizePath(output_dir), "\n")
if (interactive()) {
  print(p)
  print(p_comparison)
}
