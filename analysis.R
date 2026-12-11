library(data.table)
library(ggplot2)

# Locate the candidate returns and statewide totals from either entry point.
input_files <- c("county_candidate_votes_2022_2026.csv", "statewide_reconciliation.csv")
source_path <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
script_arg <- grep("^--file=", commandArgs(), value = TRUE)
if (is.null(source_path) && length(script_arg)) {
  source_path <- sub("^--file=", "", script_arg[1])
}
source_dir <- if (is.null(source_path)) "." else dirname(source_path)
data_dirs <- unique(c(
  Sys.getenv("TEXAS_VOTE_DATA_DIR", unset = NA_character_),
  file.path(source_dir, "data"), "data", ".", ".."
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

# Print the analysis outputs when running the script directly.
if (!isTRUE(getOption("texas.vote.report"))) {
  print(check)
  print(governor_summary)
  print(statewide)
  print(rank_examples)
  print(comparison_summary)
  print(model_summary)
  print(concentration)
  print(lead_summary)

  if (interactive()) {
    print(p)
    print(p_comparison)
  }
}
