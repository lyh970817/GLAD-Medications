# Drugs excluded from every analysis of stopping because of side effects
# (owner ruling 2026-11-19).
#
# Why: a Qualtrics display-logic fault. The item "Did you have to stop taking
# it because of side effects?" was not shown for trazodone (in the standalone
# medication survey for most of 2018-19, and always in the SA8 sign-up survey)
# and for doxepin (always) when side effects were ticked for the drug. A
# "stopped = 1" can only come from a record with side effects ticked, while the
# designed zeros from records without side effects (n_se = 0, munge/01) all
# survive, so these drugs' known stopping outcomes are biased towards 0 (on
# the 2026-11 full-cohort export, trazodone 25.6% stopped of its known stop
# statuses against 46.4% of its answered stop items; doxepin has no answered
# stop item at all).
#
# Rule for "affected": more than 15% of a drug's records with at least one side
# effect ticked have no stop answer (any non-answer: not shown, seen and not
# answered, ...), counted over the analysed records (taken-drug rows of the
# participants in the frames, i.e. after the diagnosis scope) pooled over both
# surveys, and at least 20 such records. Nortriptyline stays (well under the
# threshold). The munge (munge/01.dat_clean.r) recomputes the rule from the raw
# stop item on every load and stops if the affected set is not exactly
# STOP_EXCLUDED_DRUGS (check_stop_exclusion()).
#
# What "excluded" means: `stopped_due_to_se` and `stopped_due_to_se_zero` are
# set to missing on every record of these drugs, including the records with no
# side effects (n_se = 0, normally coded 0 = not stopped). Everything derived
# from them follows: the per-participant treatment discontinuation proportion
# (`intolerance`, neither numerator nor denominator counts them), the
# within/between stopping terms (the participant's mean is over the other
# drugs), every model with stopping as outcome or predictor (their rows drop
# out by missingness), and the descriptive stopping counts. These drugs stay in
# every other analysis.
STOP_EXCLUDED_DRUGS <- c("doxepin", "trazodone")

STOP_EXCLUSION_RULE <- list(
  min_unanswered_share = 0.15, # affected when the share is above this
  min_records = 20L            # ... on at least this many side-effect-ticked records
)

# The stopping columns of `dat_long` the exclusion sets to missing.
STOP_EXCLUSION_COLUMNS <- c("stopped_due_to_se", "stopped_due_to_se_zero")

# Per drug: the records with at least one side effect ticked, how many of them
# have no stop answer, the share, and the answered-stop percentage stopped.
# `records` has one row per taken drug with columns `drug`, `n_se_ticked` (the
# number of side effects ticked) and `stopped` (the raw stop item, sentinel
# coded; answered() in lib/01.munge_helpers.r).
stop_item_unanswered <- function(records) {
  records %>%
    filter(n_se_ticked > 0) %>%
    group_by(drug) %>%
    dplyr::summarise(
      se_records = n(),
      no_stop_answer = sum(!answered(stopped)),
      share = no_stop_answer / se_records,
      answered_pct_stopped = if (any(answered(stopped))) 100 * mean(stopped[answered(stopped)] == 1) else NA_real_,
      .groups = "drop"
    ) %>%
    dplyr::arrange(dplyr::desc(share), drug)
}

# The drugs the rule marks as affected, sorted.
stop_item_affected_drugs <- function(tab, rule = STOP_EXCLUSION_RULE) {
  sort(tab$drug[tab$share > rule$min_unanswered_share & tab$se_records >= rule$min_records])
}

# Stops unless the affected set is exactly `expected`, naming the drugs that
# differ; otherwise returns the affected set invisibly.
check_stop_exclusion <- function(tab, expected = STOP_EXCLUDED_DRUGS, rule = STOP_EXCLUSION_RULE) {
  affected <- stop_item_affected_drugs(tab, rule)
  describe <- function(d) {
    r <- tab[tab$drug %in% d, ]
    if (!nrow(r)) {
      return(paste0(d, " (no side-effect-ticked records)", collapse = ", "))
    }
    missing_d <- setdiff(d, r$drug)
    paste(c(
      sprintf("%s (%d of %d unanswered, %.1f%%%s)", r$drug, r$no_stop_answer, r$se_records, 100 * r$share,
        ifelse(r$se_records < rule$min_records, paste0("; under the ", rule$min_records, "-record floor"), "")),
      if (length(missing_d)) paste0(missing_d, " (no side-effect-ticked records)")
    ), collapse = ", ")
  }
  new_d <- setdiff(affected, expected)
  gone_d <- setdiff(expected, affected)
  if (length(new_d) || length(gone_d)) {
    stop(
      "Stop-item exclusion (owner ruling 2026-11-19, lib/15.stop_exclusion.r): the rule (more than ",
      100 * rule$min_unanswered_share, "% of side-effect-ticked records without a stop answer, on at least ",
      rule$min_records, " such records) no longer marks exactly ", paste(expected, collapse = ", "), ". ",
      if (length(new_d)) paste0("Now affected but not excluded: ", describe(new_d), ". ") else "",
      if (length(gone_d)) paste0("Excluded but no longer affected: ", describe(gone_d), ". ") else "",
      "The export has changed; re-examine the stop item before changing STOP_EXCLUDED_DRUGS.",
      call. = FALSE
    )
  }
  invisible(affected)
}

# `data` with the stopping columns set to missing on every row of the excluded
# drugs.
apply_stop_exclusion <- function(data, drug_col = "medication", drugs = STOP_EXCLUDED_DRUGS,
                                 cols = intersect(STOP_EXCLUSION_COLUMNS, names(data))) {
  hit <- as.character(data[[drug_col]]) %in% drugs
  for (v in cols) {
    data[[v]][hit] <- NA
  }
  data
}

# Footnote sentence for every table with stopping because of side effects as
# outcome or predictor (src/04, src/06).
stop_exclusion_note <- function(drugs = STOP_EXCLUDED_DRUGS) {
  d <- paste(sort(drugs), collapse = " and ")
  paste0(
    toupper(substring(d, 1, 1)), substring(d, 2), " are excluded from every analysis of stopping because of side effects (as outcome, as predictor and ",
    "in the treatment discontinuation proportion): for these drugs the survey did not show the stop item for ",
    "most medications with side effects, so their known stop status is biased towards not stopped. ",
    "They remain in all other analyses."
  )
}

# TRUE for a table about stopping: its outcome is the stop item, or one of its
# rows is a stopping predictor (the GLMM terms or the per-participant
# discontinuation proportion).
involves_stopping <- function(outcome = NULL, parameters = character()) {
  identical(outcome, "Stopped due to Side Effects") ||
    any(grepl("^(Stopped due to Side Effects|Treatment discontinuation)", parameters))
}
