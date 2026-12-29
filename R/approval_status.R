# ---------------------------------------------------------------------------
# approval_status.R -- conditional approvals that have ended
#
# A conditional approval lasts one year, renewable to five. If the sponsor has
# not earned full approval by then it simply lapses, and the product becomes an
# unapproved animal drug that cannot legally be sold. FDA announces this in a
# Dear Veterinarian letter. Its catalog has no status code for it (only
# approved, granted, revoked, voluntarily withdrawn), and the name keeps its
# "-CA1" suffix, so detect_conditional() goes on calling the product
# conditionally approved.
#
# Two sources, unioned:
#   data/reference/approval_ended.csv   curated, with the end date and reason
#   FDA letters (07_safety_alerts.R)    a letter titled "... No Longer
#       Conditionally Approved" that names the product. Weekly, so a new lapse
#       shows before anyone has edited the CSV.
#
# Applied when the app loads rather than in 02_tidy_greenbook.R, because the
# weekly run refreshes the letters without rebuilding those tables.
#
# Only products still detected as conditional are touched. If one later earns
# full approval it loses the -CA1 name, and the override stops applying.
# ---------------------------------------------------------------------------

library(dplyr)
library(stringr)

UNAPPROVED_CATEGORY <- "Unapproved"
UNAPPROVED_STATUS   <- "Approval ended"   # short: the Status column clips

ENDED_TITLE <- regex("no longer conditionally[ -]approved", ignore_case = TRUE)

#' One row per application whose conditional approval has ended. `ended` and
#' `reason` are NA when only a letter, not the CSV, says so.
find_ended_approvals <- function(applications, products, letters, curated) {
  conditional <- applications |>
    filter(isConditional, marketStatus != "Voluntarily withdrawn") |>
    select(applicationId, applicationNumber)

  from_csv <- conditional |>
    inner_join(curated |>
                 transmute(applicationNumber = as.integer(application_number),
                           ended = as.Date(ended), reason, title, url),
               by = "applicationNumber")

  # Matched on product name only: an ingredient match would condemn every
  # other product containing the same drug.
  from_letters <- letters |>
    filter(kind == "letter", matchedBy == "product name",
           str_detect(title, ENDED_TITLE)) |>
    inner_join(products |> distinct(proprietaryNameId, applicationId),
               by = "proprietaryNameId") |>
    inner_join(conditional, by = "applicationId") |>
    transmute(applicationId, applicationNumber, ended = as.Date(NA),
              reason = NA_character_, title, url)

  # CSV first, so its date and reason win.
  bind_rows(from_csv, from_letters) |> distinct(applicationId, .keep_all = TRUE)
}

#' Relabel ended approvals in `applications` or `search_index`; both carry
#' applicationNumber, category and marketStatus.
mark_ended_approvals <- function(df, ended) {
  hit <- df$applicationNumber %in% ended$applicationNumber
  df$category[hit]     <- UNAPPROVED_CATEGORY
  df$marketStatus[hit] <- UNAPPROVED_STATUS
  if ("isConditional" %in% names(df))    df$isConditional[hit]    <- FALSE
  if ("fdaTypeDisagrees" %in% names(df)) df$fdaTypeDisagrees[hit] <- FALSE
  df
}
