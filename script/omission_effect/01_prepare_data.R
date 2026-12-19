## Purpose: build the variables of the omission-effect paper from the experimental data and
##   save them for 02_tests.R.
## Input:   data/green_costs/final/merged.rds
## Output:  output/omission_effect/prepared.rds  (list: contests, persons, notes)
## Run:     Rscript --vanilla script/omission_effect/01_prepare_data.R   (from the project root)
## Packages: base R only.

main_input <- "data/green_costs/final/merged.rds"
output_file <- "output/omission_effect/prepared.rds"

## ---- 1. Data and checks ------------------------------------------------------------------
## Sample: second-wave respondents in the analysis sample; first-wave respondents who are not
## in the second wave (external sample for the gap).
raw <- readRDS(main_input)
wave1 <- as.data.frame(raw[raw$wave == 1 & raw$eligible_quality8, ])
wave2_ids <- unique(raw$person_id[raw$wave == 2])
data <- as.data.frame(raw[raw$wave == 2 & raw$eligible_quality8 &
                            !is.na(raw$w_survey_w2_quality8), ])
rm(raw)
data$person_index <- match(data$person_id, sort(unique(data$person_id)))
n_persons <- max(data$person_index)

issues <- c("taxes", "infrastructure", "defense", "immigration", "transgender", "abortion")
position_letter <- c(left = "L", center = "C", right = "R")
position_columns <- as.vector(t(outer(issues, c("L", "C", "R"),
                                      function(a, b) paste0("pol_", a, "_rating_", b))))
position_names <- sub("pol_", "", sub("_rating_", "_", position_columns))  # e.g. taxes_L
parties_de <- c("cdu_csu", "spd", "greens_de", "fdp", "afd", "linke", "bsw")
parties_uk <- c("reform", "greens_uk", "labour", "libdem", "conservative", "snp", "plaid")
n_positions <- length(position_names)

stopifnot(
  "2,514 respondents x 24 contests" =
    nrow(data) == 60336 && n_persons == 2514 && all(table(data$person_index) == 24),
  "choice is 0/1" = all(data$cc_vote_1 %in% 0:1))

## Respondent-level table: the position and party items are constant within respondent.
person_level_columns <- c(position_columns, grep("^party_rating_", names(data), value = TRUE))
constant_within <- function(frame, id) {
  all(sapply(person_level_columns, function(column) {
    all(tapply(frame[[column]], frame[[id]],
               function(z) length(unique(z[!is.na(z)]))) <= 1)
  }))
}
stopifnot("pol_ and party_rating_ constant within respondent" =
            constant_within(data, "person_index"))
persons <- data[!duplicated(data$person_index), ]
persons <- persons[order(persons$person_index), ]
position_ratings <- as.matrix(persons[, position_columns])
colnames(position_ratings) <- position_names
is_germany <- persons$country == "DE"
party_ratings <- matrix(NA_real_, n_persons, 7)   # columns: the seven parties of her country
party_ratings[is_germany, ] <- as.matrix(persons[is_germany, paste0("party_rating_", parties_de)])
party_ratings[!is_germany, ] <- as.matrix(persons[!is_germany, paste0("party_rating_", parties_uk)])
stopifnot("position ratings within 0-10" = all(position_ratings >= 0 & position_ratings <= 10),
          "party ratings within 0-10" = all(party_ratings >= 0 & party_ratings <= 10, na.rm = TRUE))

## Labels are hidden for a whole respondent or shown for a whole respondent.
labels_hidden <- data$cc_c1_party_text == "hidden"
share_hidden <- tapply(labels_hidden, data$person_index, mean)
stopifnot("labels hidden for both candidates or neither" =
            all(labels_hidden == (data$cc_c2_party_text == "hidden")),
          "labels hidden or shown for a whole respondent" = all(share_hidden %in% c(0, 1)))
cat("respondents with hidden labels:", sum(share_hidden == 1),
    "; shown:", sum(share_hidden == 0), "\n")

## ---- 2. Variables ------------------------------------------------------------------------
## Policy difference: own rating of candidate 1's positions minus candidate 2's, two issues.
position_of <- function(candidate, issue_number) {
  as.character(data[[sprintf("cc_c%d_policy%d_position", candidate, issue_number)]])
}
issue_of <- function(issue_number) data[[sprintf("cc_policy%d_issue", issue_number)]]
own_rating <- function(issue, position) {
  column <- match(paste(issue, position_letter[position], sep = "_"), position_names)
  position_ratings[cbind(data$person_index, column)]
}
ratings <- list()
for (candidate in 1:2) for (issue_number in 1:2) {
  recomputed <- own_rating(issue_of(issue_number), position_of(candidate, issue_number))
  stored <- data[[sprintf("cc_c%d_policy%d_rating", candidate, issue_number)]]
  stopifnot("own ratings recomputed from the pol_ items equal the stored ratings" =
              all(recomputed == stored) && !anyNA(recomputed))
  ratings[[paste0(candidate, issue_number)]] <- recomputed
}
policy_difference <- (ratings[["11"]] + ratings[["12"]]) - (ratings[["21"]] + ratings[["22"]])
stopifnot("policy difference equals cc_policy1_rating + cc_policy2_rating" =
            all(policy_difference == data$cc_policy1_rating + data$cc_policy2_rating))

## Valence difference: +1 if candidate 2 carries the negative statement, -1 if candidate 1 does.
is_negative_text <- function(text) grepl("scrutiny|Unemployment increased|Crime increased", text)
negative_valence_1 <- as.integer(is_negative_text(data$cc_c1_valence_text))
negative_valence_2 <- as.integer(is_negative_text(data$cc_c2_valence_text))
valence_difference <- negative_valence_2 - negative_valence_1
stopifnot("candidate 1 carries the negative statement iff cc_vminus == 1" =
            all(negative_valence_1 == (data$cc_vminus == 1)),
          "candidate 2 carries the negative statement iff cc_vminus == -1" =
            all(negative_valence_2 == (data$cc_vminus == -1)),
          "valence item is control iff no negative statement" =
            all((data$cc_valence_item == "control") == (data$cc_vminus == 0)),
          "candidate with the negative statement is chosen less often" =
            mean(data$cc_vote_1[valence_difference == 1]) >
              mean(data$cc_vote_1[valence_difference == 0]) &&
            mean(data$cc_vote_1[valence_difference == -1]) <
              mean(data$cc_vote_1[valence_difference == 0]))

## Climate statement: only candidate 1 carries one.
neutral_texts <- unique(c(data$cc_c1_climate_text[data$cc_cplus == 0], data$cc_c2_climate_text))
stopifnot("candidate 1 shows a climate statement iff cc_cplus == 1" =
            all((!(data$cc_c1_climate_text %in% neutral_texts)) == (data$cc_cplus == 1)),
          "candidate 2 never shows a climate statement" =
            !any(data$cc_c2_climate_text %in%
                   setdiff(data$cc_c1_climate_text[data$cc_cplus == 1], neutral_texts)),
          "climate item is control iff no climate statement" =
            all((data$cc_climate_item == "control") == (data$cc_cplus == 0)))

## Kind of contest and identical positions.
kind <- ifelse(labels_hidden, "no labels",
               ifelse(data$cc_c1_party_text == data$cc_c2_party_text,
                      "same party", "different parties"))
identical_positions <- position_of(1, 1) == position_of(2, 1) & position_of(1, 2) == position_of(2, 2)
stopifnot("policy difference is 0 for identical positions" = all(policy_difference[identical_positions] == 0))
cat("contests by kind:\n"); print(table(kind))

## Sample used for the gap scale and the gap groups: contests without labels and same-party
## contests with different positions.
in_gap_sample <- kind %in% c("no labels", "same party") & !identical_positions

## ---- 3. Imagined party gap (Measuring the Imagined Party Difference) ---------------------
## Step 1: correlation between support for a position and closeness of a party, within a country.
## Leave-one-out within the second wave: array [respondent, position, party].
loo_correlations <- function(positions, parties) {
  out <- array(NA_real_, c(nrow(positions), n_positions, 7))
  for (position in seq_len(n_positions)) for (party in 1:7) {
    x <- positions[, position]; y <- parties[, party]
    complete <- !is.na(x) & !is.na(y)
    x0 <- ifelse(complete, x, 0); y0 <- ifelse(complete, y, 0)
    n <- sum(complete) - complete
    sum_x <- sum(x0) - x0; sum_y <- sum(y0) - y0
    sum_xx <- sum(x0^2) - x0^2; sum_yy <- sum(y0^2) - y0^2; sum_xy <- sum(x0 * y0) - x0 * y0
    denominator <- (n * sum_xx - sum_x^2) * (n * sum_yy - sum_y^2)
    out[, position, party] <- ifelse(
      n >= 3 & denominator > 0,
      (n * sum_xy - sum_x * sum_y) / sqrt(pmax(denominator, 1e-300)), NA)
  }
  out
}
correlations_loo <- array(NA_real_, c(n_persons, n_positions, 7))
for (country in c("DE", "UK")) {
  rows <- which(persons$country == country)
  correlations_loo[rows, , ] <- loo_correlations(position_ratings[rows, ], party_ratings[rows, ])
}
check_row <- 1
others <- which(persons$country == persons$country[check_row] & seq_len(n_persons) != check_row)
stopifnot("leave-one-out correlation equals stats::cor on the other respondents" =
            abs(cor(position_ratings[others, 1], party_ratings[others, 1], use = "complete.obs") -
                  correlations_loo[check_row, 1, 1]) < 1e-9)
cat("leave-one-out correlation cells that are NA:", sum(is.na(correlations_loo)), "\n")

## External sample: first-wave respondents who are not in any second-wave row.
external <- wave1[!(wave1$person_id %in% wave2_ids), ]
stopifnot("external sample: position and party items constant within respondent" =
            constant_within(external, "person_id"))
external <- external[!duplicated(external$person_id), ]
stopifnot("external sample has about 750 respondents" = nrow(external) > 650 && nrow(external) < 850)
cat("external respondents by country:\n"); print(table(external$country))

## One correlation matrix [position, party] per country, from the external respondents.
external_correlations <- function(country) {
  rows <- external$country == country
  party_names <- if (country == "DE") parties_de else parties_uk
  positions <- as.matrix(external[rows, position_columns])
  parties <- as.matrix(external[rows, paste0("party_rating_", party_names)])
  out <- matrix(NA_real_, n_positions, 7)
  for (position in seq_len(n_positions)) for (party in 1:7) {
    complete <- !is.na(positions[, position]) & !is.na(parties[, party])
    x <- positions[complete, position]; y <- parties[complete, party]
    if (sum(complete) >= 3 && sd(x) > 0 && sd(y) > 0) out[position, party] <- cor(x, y)
  }
  out
}
correlations_wave1 <- array(NA_real_, c(n_persons, n_positions, 7))
for (country in c("DE", "UK")) {
  matrix_country <- external_correlations(country)
  for (person in which(persons$country == country)) correlations_wave1[person, , ] <- matrix_country
}
correlations_wave1[is.na(correlations_wave1)] <- 0
## Main version: Scottish National Party and Plaid Cymru (party slots 6 and 7 in the UK)
## from the second-wave leave-one-out correlations; zero version: set to 0.
is_uk <- persons$country == "UK"
correlations_main <- correlations_wave1
correlations_zero <- correlations_wave1
for (party in 6:7) {
  correlations_main[is_uk, , party] <- correlations_loo[is_uk, , party]
  correlations_zero[is_uk, , party] <- 0
}

## Step 3 input: closeness of each party measured from her mean over the parties she rated;
## a party she did not rate contributes 0.
mean_closeness <- rowMeans(party_ratings, na.rm = TRUE)
closeness <- party_ratings - ifelse(is.nan(mean_closeness), 0, mean_closeness)
closeness[is.na(closeness)] <- 0

## Step 2 and 3: for each party the difference of the summed correlations of the two
## candidates' positions, times her closeness, summed over parties (before scaling).
position_index <- function(candidate, issue_number) {
  match(paste(issue_of(issue_number), position_letter[position_of(candidate, issue_number)],
              sep = "_"), position_names)
}
raw_gap <- function(correlations, first_a, first_b, second_a, second_b) {
  gap <- numeric(nrow(data))
  for (party in 1:7) {
    party_difference <- (correlations[cbind(data$person_index, first_a, party)] +
                           correlations[cbind(data$person_index, first_b, party)]) -
      (correlations[cbind(data$person_index, second_a, party)] +
         correlations[cbind(data$person_index, second_b, party)])
    party_difference[is.na(party_difference)] <- 0
    gap <- gap + party_difference * closeness[data$person_index, party]
  }
  gap
}
index_1a <- position_index(1, 1); index_1b <- position_index(1, 2)
index_2a <- position_index(2, 1); index_2b <- position_index(2, 2)

## Step 4: divide by the standard deviation across the contests of the gap sample.
imagined_gap <- function(correlations) {
  gap <- raw_gap(correlations, index_1a, index_1b, index_2a, index_2b)
  swapped <- raw_gap(correlations, index_2a, index_2b, index_1a, index_1b)
  stopifnot("swapping the candidates flips the sign of the gap" = max(abs(gap + swapped)) < 1e-12,
            "the gap is exactly 0 for identical positions" = all(gap[identical_positions] == 0))
  gap / sd(gap[in_gap_sample])
}
gap <- imagined_gap(correlations_main)
gap_loo <- imagined_gap(correlations_loo)
gap_wave1_zero <- imagined_gap(correlations_zero)
cat("correlation of the main gap with the leave-one-out gap:",
    round(cor(gap[in_gap_sample], gap_loo[in_gap_sample]), 3), "\n")

## ---- 4. Gap groups (low gap and large gap) -----------------------------------------------
## Lowest quarter of |gap| is "low", highest quarter "large"; identical positions and
## different-party contests belong to no group.
quartile_groups <- function(gap, eligible) {
  cutoffs <- quantile(abs(gap[eligible]), c(0.25, 0.75), names = FALSE)
  groups <- ifelse(abs(gap) <= cutoffs[1], "low", ifelse(abs(gap) > cutoffs[2], "large", "middle"))
  groups[!eligible] <- NA
  attr(groups, "cutoffs") <- cutoffs
  groups
}
gap_group <- quartile_groups(gap, in_gap_sample)
gap_group_loo <- quartile_groups(gap_loo, in_gap_sample)
gap_group_wave1_zero <- quartile_groups(gap_wave1_zero, in_gap_sample)
## Within-kind quartiles of the main gap.
gap_group_within <- rep(NA_character_, nrow(data))
for (contest_kind in c("no labels", "same party")) {
  rows <- kind == contest_kind & in_gap_sample
  gap_group_within[rows] <- quartile_groups(gap, rows)[rows]
}
cat("main gap, pooled |gap| cut-offs (first and third quartile):",
    round(attr(gap_group, "cutoffs"), 3), "\n")
print(table(kind, gap_group = gap_group, useNA = "ifany"))
gap_group <- as.vector(gap_group); gap_group_loo <- as.vector(gap_group_loo)
gap_group_wave1_zero <- as.vector(gap_group_wave1_zero)

## ---- 5. Lean (Assumption 3 test) ---------------------------------------------------------
## Closeness of the parties of the right minus that of the left, divided by its SD.
right_parties <- list(DE = c("cdu_csu", "fdp", "afd"), UK = c("conservative", "reform"))
left_parties <- list(DE = c("spd", "greens_de", "linke"), UK = c("labour", "greens_uk"))
lean_unscaled <- sapply(seq_len(n_persons), function(person) {
  country <- persons$country[person]
  party_names <- if (country == "DE") parties_de else parties_uk
  ratings_person <- setNames(party_ratings[person, ], party_names)
  mean(ratings_person[right_parties[[country]]], na.rm = TRUE) -
    mean(ratings_person[left_parties[[country]]], na.rm = TRUE)
})
lean_unscaled[is.nan(lean_unscaled)] <- NA
lean <- lean_unscaled / sd(lean_unscaled, na.rm = TRUE)

## ---- 6. Save -----------------------------------------------------------------------------
contests <- data.frame(
  person_id = data$person_id, country = data$country, kind = kind,
  identical = identical_positions, chose_candidate_1 = data$cc_vote_1,
  policy_difference = policy_difference, valence_difference = valence_difference,
  gap = gap, gap_loo = gap_loo, gap_wave1_zero = gap_wave1_zero,
  gap_group = gap_group, gap_group_loo = gap_group_loo,
  gap_group_wave1_zero = gap_group_wave1_zero, gap_group_within = gap_group_within,
  valence_item = as.character(data$cc_valence_item), climate_item = factor(data$cc_climate_item),
  candidate_1_left = data$cc_c1_screen_side == "left",
  chronological_task = data$chronological_task, stringsAsFactors = FALSE)
stopifnot(nrow(contests) == 60336)

persons_table <- data.frame(person_id = persons$person_id, country = persons$country, lean = lean,
                            stringsAsFactors = FALSE)

notes <- c(
  "contests: one row per second-wave analysis-sample contest (60,336 rows, 24 per respondent)",
  "person_id, country: respondent id; DE or UK",
  "kind: 'no labels', 'same party' (labels shown, same party) or 'different parties'",
  "identical: TRUE if both candidates take the same position on both issues",
  "chose_candidate_1: 1 if candidate 1 was chosen",
  "policy_difference: own rating (0-10) of candidate 1's positions minus candidate 2's, summed over the two issues",
  "valence_difference: +1 if candidate 2 carries the negative valence statement, -1 if candidate 1 does, 0 otherwise",
  "gap: main imagined party gap (first-wave external correlations; SNP and Plaid from second-wave leave-one-out), divided by its SD over no-label and same-party contests with different positions",
  "gap_loo: gap from leave-one-out correlations within the second wave; gap_wave1_zero: first-wave correlations with SNP and Plaid set to 0",
  "gap_group, gap_group_loo, gap_group_wave1_zero: 'low' (|gap| <= first quartile), 'large' (> third quartile), 'middle'; pooled quartiles over no-label and same-party contests with different positions; NA otherwise",
  "gap_group_within: the same for the main gap with quartiles computed within each kind of contest",
  "valence_item: control, crime, unemployment, corruption_gifts, corruption_hiring, corruption_contracts",
  "climate_item: control or one of nine climate items (factor)",
  "candidate_1_left: candidate 1 is on the left of the screen",
  "chronological_task: order of the task in the source file",
  "persons: one row per respondent (2,514) with person_id, country and lean",
  "lean: closeness of the right parties minus the left parties (DE right cdu_csu, fdp, afd, left spd, greens_de, linke; UK right conservative, reform, left labour, greens_uk), divided by its SD across respondents, not centred")

dir.create(dirname(output_file), showWarnings = FALSE, recursive = TRUE)
saveRDS(list(contests = contests, persons = persons_table, notes = notes), output_file)
cat("saved", output_file, "\n")
