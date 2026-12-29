# ---------------------------------------------------------------------------
# pages.R -- the HTML of every page of the plain web version, made in R
#
# The Shiny app builds these pages in the visitor's browser, which means
# shipping R to every visitor. Here the same code runs once, at build time, and
# only the finished HTML is published. web/app.js does searching and moving
# between pages; it makes no clinical statement of its own.
#
# Copied from app/app.R and kept as close to it as possible, so the two can be
# compared (web/tests/). Needs app/global.R to be sourced first.
#
# Two things depend on the day the page is *read*, so app.js finishes them:
#   .gb-checked[data-checked]    adds the 'over two weeks ago' warning
#   a[data-published]            drops guidelines past GUIDELINE_MAX_AGE_YEARS
# ---------------------------------------------------------------------------

# Plain Bootstrap markup in place of bslib's, which needs its own JavaScript.
card <- function(...) div(class = "card gb-card", ...)
card_body <- function(...) div(class = "card-body", ...)
layout_columns <- function(col_widths, ...) {
  div(class = "row", map(list(...), function(x) div(class = "col-md-4", x)))
}

# -- home --------------------------------------------------------------------

#' The date of the next scheduled refresh, given the date of the last one.
#'
#' The job runs on the 6th of each month, so this is simply the next 6th after
#' `after`. Derived from the stored run date rather than from Sys.Date() so the
#' whole banner is a property of the data: two people opening the site on
#' different days see the same line, and it cannot drift on a stale build.
next_check <- function(after) {
  sixth <- as.Date(format(after, "%Y-%m-06"))
  if (sixth > after) sixth else seq(sixth, by = "1 month", length.out = 2)[2]
}

#' Opens the report that update_report() renders into the page's <dialog>.
update_link <- function(text) {
  tags$button(type = "button", class = "btn btn-link p-0 border-0 align-baseline",
              id = "show_update", text)
}

#' The "what changed" line under the title.
#'
#' Shows the headline counts from the most recent refresh and opens the full
#' report. A quiet month still says so with its date, because "checked on the
#' 6th, nothing changed" is information -- silence would be indistinguishable
#' from the update having stopped running.
#'
#' The date alone was read as "this updates daily" -- it is stored, not
#' computed, and only moves when the pipeline runs. Naming the next check makes
#' the monthly cadence visible, so a reader can tell current from stale without
#' knowing the schedule.
update_banner <- function() {
  run <- latest_run()
  if (is.null(run)) return(NULL)

  total <- run$nAdded + run$nChanged + run$nWithdrawn + run$nConverted
  when <- format(run$runDate, "%d %B %Y")

  nxt  <- next_check(run$runDate)
  nxt_txt <- format(nxt, if (format(nxt, "%Y") == format(run$runDate, "%Y"))
                           "%d %B" else "%d %B %Y")

  bits <- c(
    if (run$nConverted > 0) sprintf("%d conditional → full approval", run$nConverted),
    if (run$nAdded > 0)     sprintf("%d new", run$nAdded),
    if (run$nChanged > 0)   sprintf("%d status change%s", run$nChanged,
                                    if (run$nChanged == 1) "" else "s"),
    if (run$nWithdrawn > 0) sprintf("%d withdrawn", run$nWithdrawn)
  )

  div(class = if (total > 0) "update-line has-changes" else "update-line",
    span(class = "update-dot"),
    if (total > 0) {
      tagList(strong(sprintf("Monthly update, %s: ", when)),
              paste(bits, collapse = " · "), " ",
              update_link("See the report"))
    } else {
      tagList(sprintf("Checked %s — no drug changes this month. ", when),
              update_link("See update history"))
    },
    span(class = "update-next", sprintf("Next check %s", nxt_txt))
  )
}

home_ui <- function() {
  tagList(
    div(class = "gb-hero",
      h1("Green Book Drug Finder"),
      # Deliberately makes no completeness claim. An earlier version opened
      # "Every FDA-approved ... drug", which asserts the extract is exhaustive
      # -- something no periodic copy of an external database can guarantee,
      # and not a claim worth defending on a clinical tool.
      p(class = "gb-sub",
        "Search for drugs by species, or search directly."),
      # Sits under the title and above the search box, so the month's changes
      # are the first thing offered rather than something to go looking for.
      update_banner()
    ),
    card(
      card_body(
        h5("Quick drug search"),
        # A real form, so Enter runs the search without any key handling.
        tags$form(id = "home_form", class = "d-flex gap-2", role = "search",
          div(style = "flex:1",
              tags$input(id = "home_query", type = "search", class = "form-control",
                         autocomplete = "off", `aria-label` = "Drug search",
                         placeholder = "Trade name, active ingredient, sponsor or application number")),
          div(tags$button(type = "submit", class = "btn btn-primary", "Search"))
        ),
        div(class = "text-muted small",
            "Punctuation and spacing are ignored, so ", tags$code("CA-1", .noWS = "after"), ", ",
            tags$code("-CA-1"), " and ", tags$code("CA1"), " all find the same products.")
      )
    ),
    div(class = "mt-4",
      h5("Browse by species"),
      p(class = "text-muted small mb-0",
        "Choosing a species filters the labeled dose and indication shown on each drug."),
      div(class = "species-grid",
        pmap(SPECIES_TILES, function(group, label, icon, major, n) {
          tags$a(
            href = paste0("#/results?species=", group),
            tagList(
              span(class = "icon", icon),
              span(class = "label", label),
              span(class = "count", if (n > 0) paste(n, "products") else "no products"),
              if (isTRUE(major)) span(class = "major", "major species") else NULL
            ),
            class = paste("btn species-tile", if (n == 0) "empty" else "")
          )
        })
      )
    ),
    # Stated on the landing page as well as on each drug page, because a
    # visitor who searches once may never scroll far enough to see it there.
    div(class = "disclaimer mt-4",
      strong("Not a substitute for the approved product label or for "),
      strong("Animal Drugs @ FDA. "),
      "This tool reformats a periodic extract of FDA's published data and may ",
      "lag the current FDA record. It shows FDA-labeled use only. Verify ",
      "against the current approved label and against ",
      tags$a(href = "https://animaldrugsatfda.fda.gov/adafda/views/#/search",
             target = "_blank", rel = "noopener", "Animal Drugs @ FDA"),
      " before prescribing."),
    div(class = "gb-footer",
      sprintf("Data from Animal Drugs @ FDA, built %s. ", DATA_BUILT),
      sprintf("%s applications, %s products.",
              format(nrow(APPLICATIONS), big.mark = ","),
              format(nrow(PRODUCTS), big.mark = ","))
    )
  )
}

# -- detail ------------------------------------------------------------------

field <- function(label, value) {
  div(div(class = "field-label", label), div(class = "field-value", value))
}

#' "1 June 2025". Windows' strftime has no %-d, hence the sub().
fmt_day <- function(d) sub("^0", "", format(d, "%d %B %Y"))

#' Alert for a product whose conditional approval has ended, or NULL.
approval_ended_ui <- function(app_id) {
  e <- ENDED_APPROVALS |> filter(applicationId == app_id) |> slice(1)
  if (nrow(e) == 0) return(NULL)
  div(class = "avail-alert avail-recall", role = "alert",
    span(class = "avail-icon", `aria-hidden` = "true", "!"),
    div(class = "avail-body",
      div(class = "avail-title", "Unapproved: conditional approval has ended"),
      paste0("FDA's conditional approval ",
             if (!is.na(e$ended)) paste0("ended on ", fmt_day(e$ended))
             else "is no longer in effect",
             ". This is now an unapproved animal drug with no legal marketing ",
             "status, and it cannot be legally sold.",
             if (!is.na(e$reason)) paste0(" ", e$reason) else "",
             " The labeling and doses below date from the conditional approval."),
      div(class = "avail-meta", "Source: ",
          tags$a(href = e$url, target = "_blank", rel = "noopener", e$title))))
}

#' "checked 18 September 2026". app.js adds the out-of-date warning, because
#' whether the check is stale depends on the day the page is read.
checked_span <- function(checked) {
  tags$span(class = "gb-checked", `data-checked` = format(checked, "%Y-%m-%d"),
            .noWS = "outside", paste0("checked ", fmt_day(checked)))
}

#' The availability section at the top of a drug page.
#'
#' An alert for each FDA shortage or discontinuation listing that matches the
#' product, with the reason, the date and the sponsor's number -- the call a
#' clinic makes next. With no listing, a single quiet line that says what was
#' checked and when, and what the check does not cover: FDA's lists hold only
#' what sponsors report, so "not listed" is not "in stock".
availability_ui <- function(pid) {
  if (nrow(AVAILABILITY_META) == 0) {
    return(div(class = "avail-quiet stale", span(class = "avail-dot"),
      span("FDA's animal drug shortage list was not checked for this build.")))
  }

  # The animal lists' date. The human list is kept from an earlier run when
  # openFDA is down, and must not make the animal check look stale.
  animal_meta <- AVAILABILITY_META |> filter(source %in% c("shortage", "discontinued"))
  checked <- min(animal_meta$checkedDate %||% AVAILABILITY_META$checkedDate)
  checked_txt <- checked_span(checked)

  hits <- AVAILABILITY |> filter(proprietaryNameId == pid)
  meta_for <- function(kind) {
    src <- if (kind == "discontinued") "discontinued" else "shortage"
    AVAILABILITY_META |> filter(source == src) |> slice(1)
  }
  contact <- function(h) {
    if (is.na(h$firm) && is.na(h$phone)) return(NULL)
    # One string up to the phone link: tagList puts a space between its
    # parts, which printed "Intervet, Inc. , 800-...".
    tagList(br(),
      paste0("Sponsor: ", coalesce(h$firm, ""), if (!is.na(h$phone)) "," else ""),
      if (!is.na(h$phone))
        tags$a(href = paste0("tel:", str_remove_all(h$phone, "[^0-9]")), h$phone)
      else NULL)
  }
  source_line <- function(h) {
    m <- meta_for(h$kind)
    div(class = "avail-meta",
      "Source: ", tags$a(href = h$sourceUrl, target = "_blank", rel = "noopener",
                         m$title %||% "FDA"),
      if (nrow(m) && !is.na(m$pageUpdated))
        sprintf(" (FDA page updated %s)", fmt_day(m$pageUpdated)) else NULL,
      " · ", checked_txt)
  }

  alerts <- map(seq_len(nrow(hits)), function(i) {
    h <- hits[i, ]
    switch(h$kind,
      shortage = div(class = "avail-alert avail-shortage", role = "alert",
        span(class = "avail-icon", `aria-hidden` = "true", "!"),
        div(class = "avail-body",
          div(class = "avail-title", "Backorder: in shortage"),
          sprintf("FDA lists %s in shortage%s.", h$fdaProduct,
                  if (!is.na(h$began)) paste0(" since ", fmt_day(h$began)) else ""),
          if (!is.na(h$reason)) paste0(" Reason: ", str_remove(h$reason, "\\.$"), ".")
          else NULL,
          contact(h),
          source_line(h))),
      discontinued = div(class = "avail-alert avail-discontinued", role = "alert",
        span(class = "avail-icon", `aria-hidden` = "true", "!"),
        div(class = "avail-body",
          div(class = "avail-title", "Discontinued by the sponsor"),
          sprintf("FDA lists %s as discontinued%s.", h$fdaProduct,
                  if (!is.na(h$posted)) paste0(" (posted ", fmt_day(h$posted), ")")
                  else ""),
          if (!is.na(h$info)) paste0(" ", str_to_sentence(h$info), ".") else NULL,
          contact(h),
          source_line(h))),
      resolved = div(class = "avail-quiet", span(class = "avail-dot"),
        span(sprintf("An FDA-listed shortage of %s was resolved%s.", h$fdaProduct,
                     if (!is.na(h$resolved)) paste0(" on ", fmt_day(h$resolved))
                     else ""),
             " ", tags$a(href = h$sourceUrl, target = "_blank", rel = "noopener",
                         "FDA shortage list"), " · ", checked_txt)),
      NULL)
  })

  # Recalls and the food-animal prohibition sit with the shortage alerts:
  # each can decide, before anything else on the page, whether to use it.
  recalls <- SAFETY_ALERTS |> filter(proprietaryNameId == pid, kind == "recall") |>
    arrange(desc(date))
  recall_alerts <- map(seq_len(nrow(recalls)), function(i) {
    r <- recalls[i, ]
    div(class = "avail-alert avail-recall", role = "alert",
      span(class = "avail-icon", `aria-hidden` = "true", "!"),
      div(class = "avail-body",
        div(class = "avail-title", sprintf("Recall, %s", fmt_day(r$date))),
        r$detail, " ",
        tags$a(href = r$url, target = "_blank", rel = "noopener", "Read FDA's notice"),
        div(class = "avail-meta",
            sprintf("Matched on %s · FDA recall list checked %s", r$matchedBy,
                    fmt_day(max(SAFETY_META$checkedDate))))))
  })

  prohibited <- DRUG_FLAGS |> filter(proprietaryNameId == pid, flag == "prohibited")
  prohibited_alert <- if (nrow(prohibited)) {
    div(class = "avail-alert avail-prohibited", role = "note",
      span(class = "avail-icon", `aria-hidden` = "true", "!"),
      div(class = "avail-body",
        div(class = "avail-title", "Extra-label use restricted in food animals"),
        map(prohibited$detail, div),
        div(class = "avail-meta",
            tags$a(href = prohibited$url[1], target = "_blank", rel = "noopener",
                   "21 CFR 530.41"),
            " · applies to extra-label use; the approved label use is unaffected.")))
  }

  quiet <- list()
  if (!any(hits$kind %in% c("shortage", "discontinued"))) {
    quiet <- c(quiet, list(
      # avail-none: app.js marks this one "stale" when the check is old.
      div(class = "avail-quiet avail-none",
        span(class = "avail-dot"),
        span("Not on FDA's animal drug shortage or discontinued lists · ",
             checked_txt, ". ",
             span(class = "text-muted",
                  "These lists hold only what sponsors report to FDA; ",
                  "distributor backorders are not included.")))))
  }

  # Human-labeled shortages, one line each: context for extra-label
  # substitution, not a statement about this product's supply.
  human <- hits |> filter(kind == "human_shortage")
  quiet <- c(quiet, map(seq_len(nrow(human)), function(i) {
    h <- human[i, ]
    div(class = "avail-quiet info", span(class = "avail-dot"),
      span(sprintf("Human-labeled %s is on FDA's drug shortage list (%s). ",
                   str_replace_all(h$fdaIngredient, fixed(" + "), " with "), h$reason),
           span(class = "text-muted", "Relevant if you substitute a human product. "),
           tags$a(href = h$sourceUrl, target = "_blank", rel = "noopener",
                  "FDA Drug Shortages")))
  }))

  tagList(alerts, recall_alerts, prohibited_alert, quiet)
}

#' Header badges for the drug page: DEA schedule, MDR1, medically important
#' antimicrobial, food-animal restriction. Each is explained further down.
flag_badges <- function(flags) {
  one <- function(flag, cls, text = NULL) {
    f <- flags |> filter(flag == !!flag)
    if (nrow(f) == 0) return(NULL)
    span(class = paste("flag-badge", cls), text %||% f$badge[1])
  }
  mdr1 <- flags |> filter(flag == "mdr1", severity != "info")
  tagList(
    one("controlled", "disp-cs"),
    if (nrow(mdr1)) span(class = "flag-badge flag-mdr1", "MDR1 caution") else NULL,
    one("antimicrobial", "flag-antimicrobial"),
    one("prohibited", "flag-prohibited", "Food-animal ELU restricted")
  )
}

#' The "Safety and regulatory notes" card: every flag and FDA letter for the
#' product, one row each, most severe first. NULL when there is nothing to say.
safety_notes_ui <- function(pid) {
  flags <- DRUG_FLAGS |> filter(proprietaryNameId == pid, flag != "prohibited")
  letters <- SAFETY_ALERTS |> filter(proprietaryNameId == pid, kind == "letter")
  if (nrow(flags) == 0 && nrow(letters) == 0) return(NULL)

  tag_for <- c(controlled = "DEA", controlled_excluded = "DEA", mdr1 = "MDR1",
               antimicrobial = "Antimicrobial", antimicrobial_nmi = "Antimicrobial",
               gfi263 = "Rx status")
  order <- c(high = 1, caution = 2, info = 3)
  flags <- flags |> arrange(order[severity], flag)

  card(card_body(
    h5("Safety and regulatory notes"),
    map(seq_len(nrow(flags)), function(i) {
      f <- flags[i, ]
      div(class = "note-row",
        span(class = paste0("note-tag note-", f$severity),
             coalesce(unname(tag_for[f$flag]), f$flag)),
        div(div(class = "note-title", f$title),
            div(class = "note-detail", f$detail),
            div(class = "note-src",
                tags$a(href = f$url, target = "_blank", rel = "noopener", "Source"))))
    }),
    map(seq_len(nrow(letters)), function(i) {
      l <- letters[i, ]
      div(class = "note-row",
        span(class = "note-tag note-caution", "FDA letter"),
        div(div(class = "note-title",
                tags$a(href = l$url, target = "_blank", rel = "noopener", l$title)),
            div(class = "note-detail",
                sprintf("From FDA's Letters to Veterinary Professionals; matched on %s.",
                        l$matchedBy))))
    })
  ))
}

#' Adverse event reports for the product's active ingredients, in the chosen
#' species if one is chosen, otherwise its labeled species with the most
#' reports. NULL when nothing has been fetched for it.
adverse_events_ui <- function(ings, sp, chosen = NULL) {
  bases <- unique(ingredient_base(ings$activeIngredientName))
  groups <- unique(sp$speciesGroup)
  if (!is.null(chosen) && chosen != "any" && chosen %in% groups) groups <- chosen
  want <- unname(AE_SPECIES[intersect(groups, names(AE_SPECIES))])

  idx <- ADVERSE_INDEX |>
    filter(base %in% bases, species %in% want) |>
    arrange(desc(nReports))
  if (nrow(idx) == 0) return(NULL)

  # At most three ingredients and two species each, so a combination product
  # does not bury the page.
  idx <- idx |> filter(base %in% head(unique(base), 3)) |>
    group_by(base) |> slice_head(n = 2) |> ungroup()
  plural <- c(Dog = "dogs", Cat = "cats", Horse = "horses", Cattle = "cattle",
              Pig = "pigs", Chicken = "chickens", Turkey = "turkeys",
              Sheep = "sheep", Goat = "goats", Rabbit = "rabbits")

  card(card_body(
    h5("Reported adverse events"),
    p(class = "text-muted small",
      "Reports submitted to FDA's Center for Veterinary Medicine that mention ",
      "this active ingredient in any product. A report shows a sign was seen ",
      "after use, not that the drug caused it, and counts rise with how widely ",
      "a drug is used. Lack of efficacy is reported as an adverse event."),
    map(seq_len(nrow(idx)), function(i) {
      x <- idx[i, ]
      who <- coalesce(unname(plural[x$species]), x$species)
      if (x$nReports == 0) {
        return(div(class = "ae-block",
          div(class = "ae-head", sprintf("%s in %s", str_to_sentence(x$base), who)),
          span(class = "muted", "No reports on file.")))
      }
      signs <- ADVERSE_EVENTS |> filter(base == x$base, species == x$species) |>
        arrange(rank)
      top <- max(signs$count, 1)
      div(class = "ae-block",
        div(class = "ae-head",
            sprintf("%s in %s: %s report%s", str_to_sentence(x$base), who,
                    format(x$nReports, big.mark = ","),
                    if (x$nReports == 1) "" else "s")),
        map(seq_len(nrow(signs)), function(j) {
          div(class = "ae-row",
            span(signs$term[j]),
            span(class = "ae-bar", span(style = sprintf("width:%.0f%%",
                                                         100 * signs$count[j] / top))),
            span(class = "ae-n", format(signs$count[j], big.mark = ",")))
        }))
    }),
    div(class = "cite",
      "Source: FDA CVM adverse event reports via ",
      tags$a(href = "https://open.fda.gov/apis/animalandveterinary/event/",
             target = "_blank", rel = "noopener", "openFDA"),
      sprintf(", fetched %s. ", fmt_day(max(idx$fetched))),
      tags$a(href = paste0("https://www.fda.gov/animal-veterinary/product-safety-information/",
                           "adverse-event-reports-animal-drugs-and-devices"),
             target = "_blank", rel = "noopener", "Report an adverse event to FDA"))
  ))
}

#' Links out, by ingredient and species: Merck Veterinary Manual, FARAD for
#' food animals, WSU for MDR1 drugs.
reference_links <- function(ings, sp, flags) {
  bases <- unique(ingredient_base(ings$activeIngredientName))
  bases <- bases[nzchar(bases)]
  merck <- map(head(bases, 3), function(b) {
    tags$a(class = "doc-link", target = "_blank", rel = "noopener",
      href = paste0("https://www.merckvetmanual.com/searchresults?query=",
                    utils::URLencode(b, reserved = TRUE)),
      strong("Merck Veterinary Manual"), " — search for ", b)
  })
  farad <- if (any(sp$speciesGroup %in% FOOD_SPECIES)) tagList(
    tags$a(class = "doc-link", href = "https://www.farad.org/", target = "_blank",
           rel = "noopener", strong("FARAD"),
           " — Food Animal Residue Avoidance Databank: withdrawal intervals and ",
           "extra-label withdrawal requests"),
    tags$a(class = "doc-link", href = "https://vetgram.farad.org/", target = "_blank",
           rel = "noopener", strong("FARAD VetGRAM"),
           " — approved drugs and label withdrawal times by species")
  )
  mdr1 <- flags |> filter(flag == "mdr1") |> distinct(url)
  wsu <- map(mdr1$url, function(u) {
    tags$a(class = "doc-link", href = u, target = "_blank", rel = "noopener",
           strong("WSU MDR1 problem drugs"),
           paste0(if (str_detect(u, "cats")) " — cats" else " — dogs",
                  ", from the Washington State University laboratory that found the mutation"))
  })
  tagList(merck, farad, wsu)
}

# -- drug page ---------------------------------------------------------------

#' One drug page, in four parts: `pre`, `dose`, `ae`, `post`.
#'
#' `dose` and `ae` depend on the species the visitor is working in, so each is a
#' named list: `any`, plus one entry per labeled species group that differs.
drug_page <- function(pid) {

    prod <- PRODUCTS |> filter(proprietaryNameId == pid) |> slice(1)
    if (nrow(prod) == 0) stop("No product ", pid)

    app  <- APPLICATIONS |> filter(applicationId == prod$applicationId) |> slice(1)
    ings <- INGREDIENTS  |> filter(applicationId == prod$applicationId)
    sp   <- SPECIES      |> filter(proprietaryNameId == pid)
    docs <- DOCUMENTS    |> filter(applicationId == prod$applicationId)
    ndc  <- NDC          |> filter(proprietaryNameId == pid)
    labels <- LABEL_LINKS |> filter(proprietaryNameId == pid) |> arrange(tier)
    flags  <- DRUG_FLAGS  |> filter(proprietaryNameId == pid)

    pioneer <- if (!is.na(app$pioneerApplicationNumber)) {
      APPLICATIONS |> filter(applicationNumber == app$pioneerApplicationNumber) |> slice(1)
    } else NULL

    # Looked up rather than recomputed; see INGREDIENT_CLASSES in global.R.
    classes <- if (nrow(ings)) {
      INGREDIENT_CLASSES |>
        filter(activeIngredientName %in% ings$activeIngredientName) |>
        pull(drugClass) |> unique()
    } else character()
    guides <- match_guidelines(GUIDELINES, classes, unique(sp$speciesGroup))

    # AMDUCA permits extra-label use only of fully approved drugs, so not of
    # conditionally approved ones, or ones whose conditional approval has ended.
    ended      <- app$category == UNAPPROVED_CATEGORY
    elu_barred <- isTRUE(app$isConditional) || ended

    pre <- tagList(
      # -- identity ----------------------------------------------------------
      card(card_body(
        div(class = "d-flex justify-content-between align-items-start flex-wrap gap-2",
          div(
            h3(prod$proprietaryName, class = "mb-1"),
            div(class = "text-muted",
                sprintf("%s %s", app$applicationType, app$applicationNumber))
          ),
          div(class = "d-flex gap-2 align-items-center flex-wrap",
            span(class = paste("badge-cat", category_class(app$category)), app$category),
            if (app$marketStatus == "Voluntarily withdrawn")
              span(class = "badge-withdrawn", "Voluntarily withdrawn") else NULL,
            flag_badges(flags)
          )
        ),
        # Where FDA's structured type field contradicts the evidence, say so
        # explicitly. The vet is being shown "Conditional Approval" while
        # FDA's own website shows "NADA", and needs to know why.
        if (isTRUE(app$fdaTypeDisagrees))
          div(class = "disclaimer mt-2",
            strong("Conditionally approved. "),
            sprintf(paste0(
              "Effectiveness has not been fully demonstrated. Note that FDA's ",
              "Animal Drugs @ FDA database types this application as \"%s\", ",
              "which is incorrect — the conditional status is confirmed by the ",
              "mandatory -CA1 name suffix%s. Always read the label."),
              app$applicationType,
              if (isTRUE(app$condByLabel))
                " and by FDA's own indication text" else
                " and by the product's DailyMed label"))
        else NULL,
        approval_ended_ui(prod$applicationId),
        # Shortage and discontinuation status, directly under the name: it is
        # the first thing that decides whether the rest of the page matters.
        availability_ui(pid),
        hr(),
        layout_columns(
          col_widths = c(4, 4, 4),
          # NDC is joined from DailyMed by name, so it is genuinely absent for
          # most products. A search link is more use to a vet than an empty
          # field, and far more use than a guessed code.
          field("NDC", if (nrow(ndc)) {
            codes <- unique(ndc$ndc)
            tagList(
              paste(head(codes, 6), collapse = ", "),
              if (length(codes) > 6)
                span(class = "muted", sprintf(" +%d more", length(codes) - 6))
              else NULL,
              if (any(ndc$matchType != "exact name"))
                div(class = "muted small",
                    "matched to a single DailyMed label by name stem")
              else NULL,
              div(tags$a(href = ndc$dailymedUrl[1], target = "_blank",
                         rel = "noopener", class = "small", "View on DailyMed"))
            )
          } else {
            tagList(
              span(class = "muted", "Not listed in DailyMed"),
              div(tags$a(
                href = paste0(
                  "https://dailymed.nlm.nih.gov/dailymed/search.cfm?query=",
                  utils::URLencode(prod$proprietaryName, reserved = TRUE)),
                target = "_blank", rel = "noopener", class = "small",
                "Search DailyMed for this product"))
            )
          }),
          field("Current status", app$marketStatus),
          field("Product type", app$category)
        ),
        layout_columns(
          col_widths = c(4, 4, 4),
          field("Active ingredients",
                if (nrow(ings)) paste(unique(ings$activeIngredientName), collapse = ", ")
                else or_none(NA)),
          field("Labeler / sponsor", or_none(app$sponsorName)),
          field("Dispensing status",
                if (nzchar(dispensing_badge(prod$dispensingStatus)))
                  HTML(dispensing_badge(prod$dispensingStatus))
                else or_none(NA))
        ),
        layout_columns(
          col_widths = c(4, 4, 4),
          field("Dosage form", or_none(prod$doseFormName)),
          field("Route", or_none(prod$routes)),
          field("Strength / specifications", or_none(prod$specifications))
        )
      )),

      # -- safety and regulatory notes --------------------------------------
      # MDR1, DEA schedule, antimicrobial status, FDA letters. Directly under
      # the identity card, because these change how the drug may be used.
      safety_notes_ui(pid),

      # -- product label -----------------------------------------------------
      # Ranked manufacturer -> FOI -> other cited source. Every source is
      # shown, not just the winner: a vet who cannot reach the manufacturer's
      # site needs the fallbacks visible rather than hidden behind the ranking.
      card(card_body(
        h5("Product label"),
        if (nrow(labels) == 0) p(class = "muted", "No label source located.")
        else tagList(
          div(class = "label-primary",
            tags$a(href = labels$url[1], target = "_blank", rel = "noopener",
                   labels$sourceName[1]),
            span(class = paste0("src-badge tier", min(labels$tier[1], 5)),
                 switch(as.character(min(labels$tier[1], 5)),
                        "1" = "Manufacturer", "2" = "Approved label",
                        "3" = "FDA label",    "4" = "FDA FOI", "Search")),
            div(class = "what-is", labels$whatItIs[1]),
            div(class = "cite", "Source: ", labels$citation[1],
                if (identical(labels$link_status[1], "blocked"))
                  " — this site blocks automated checks; open it in your browser"
                else NULL)
          ),
          if (nrow(labels) > 1) tagList(
            div(class = "field-label", style = "margin-top:.9rem", "Other sources"),
            div(map(2:nrow(labels), function(i) {
              tags$a(class = "doc-link", href = labels$url[i], target = "_blank",
                     rel = "noopener",
                     strong(labels$sourceName[i]),
                     span(class = "what-is", style = "display:block",
                          labels$whatItIs[i]),
                     span(class = "cite", "Source: ", labels$citation[i]))
            }))
          ) else NULL
        )
      )),

      # -- species and labeled use -----------------------------------------
      card(card_body(
        h5("Labeled species and use class"),
        if (nrow(sp) == 0) p(class = "muted", "No species listed.") else
          div(map(seq_len(nrow(sp)), function(i) {
            div(class = "mb-1",
              strong(sp$speciesName[i]),
              if (!is.na(sp$useClass[i]) && nzchar(sp$useClass[i]))
                span(" — ", sp$useClass[i]) else NULL)
          }))
      ))
    )

    dose_card <- function(species) {
    species_label <- function() SPECIES_GROUPS$label[SPECIES_GROUPS$group == species]
    # Dosing is filtered to the chosen species when we can tell which
    # population headers belong to it. FDA does not link ail headers to
    # species codes, so we match on the header text naming the species or its
    # use classes -- and fall back to showing everything rather than hiding
    # doses we cannot confidently attribute.
    dose <- DOSING |> filter(proprietaryNameId == pid)
    g <- species
    dose_note <- NULL
    if (!is.null(g) && g != "any" && nrow(dose) > 0) {
      sp_g <- sp |> filter(speciesGroup == g)
      if (nrow(sp_g) > 0) {
        terms <- norm_text(c(sp_g$speciesName, sp_g$useClass,
                             SPECIES_GROUPS$label[SPECIES_GROUPS$group == g]))
        terms <- unique(terms[nzchar(terms)])
        hdr <- norm_text(dose$populationHeader)
        keep <- map_lgl(hdr, function(h) any(str_detect(h, fixed(terms))) ||
                                          !nzchar(h))
        if (any(keep)) {
          dose <- dose[keep, , drop = FALSE]
          dose_note <- sprintf("Showing doses labeled for %s.", species_label())
        } else {
          dose_note <- paste0(
            "FDA does not separate this product's dose statements by species, ",
            "so all labeled doses are shown.")
        }
      }
    }

      # -- dosing ------------------------------------------------------------
      card(card_body(
        h5("Labeled dose and indication"),
        div(class = "disclaimer mb-3",
          strong("FDA-labeled use. "),
          "Everything in this section is taken from the approved label as ",
          "published by FDA. ",
          if (elu_barred)
            tagList(
              strong("Extra-label use is not permitted. "),
              if (ended)
                "AMDUCA allows it only for fully approved drugs, and this drug is no longer approved."
              else paste0(
                "This drug is conditionally approved, and AMDUCA allows ",
                "extra-label use only for fully approved drugs. Use it only for ",
                "the species, doses, routes and indications on the label."))
          else paste0(
            "Any use outside these species, doses, routes or ",
            "indications is extra-label and is your professional responsibility ",
            "under AMDUCA. This app does not provide extra-label dosing."),
          br(), br(),
          strong("This tool is not a substitute for the approved product "),
          strong("label or for Animal Drugs @ FDA. "),
          "It reformats FDA's published data and may lag the current record. ",
          "Verify against the label and ",
          tags$a(href = "https://animaldrugsatfda.fda.gov/adafda/views/#/search",
                 target = "_blank", rel = "noopener", "Animal Drugs @ FDA"),
          " before prescribing."),
        if (!is.null(dose_note)) p(class = "text-muted small", dose_note) else NULL,
        if (nrow(dose) == 0) p(class = "muted", "No dose statements published for this product.")
        else div(map(seq_len(nrow(dose)), function(i) {
          div(class = "dose-card",
            if (!is.na(dose$populationHeader[i]) && nzchar(dose$populationHeader[i]))
              div(class = "dose-pop", dose$populationHeader[i]) else NULL,
            div(class = "field-label", "Indication"),
            div(class = "field-value", fda_html(dose$indicationHtml[i]) %||%
                                        or_none(dose$indication[i])),
            div(class = "field-label", "Dose"),
            div(class = "field-value", fda_html(dose$dosageHtml[i]) %||%
                                        or_none(dose$dosage[i])),
            if (!is.na(dose$limitation[i]) && nzchar(dose$limitation[i]))
              tagList(div(class = "field-label", "Limitations"),
                      div(class = "field-value", fda_html(dose$limitationHtml[i])))
            else NULL
          )
        })),
        if (!is.na(prod$withdrawalPeriod) && nzchar(prod$withdrawalPeriod))
          tagList(hr(), div(class = "field-label", "Withdrawal period"),
                  div(class = "field-value", fda_html(prod$withdrawalHtml)))
        else NULL
      ))
    }

    post <- tagList(
      # -- documents ---------------------------------------------------------
      card(card_body(
        h5("Documents and further reading"),
        if (nrow(docs) == 0) p(class = "muted", "No documents published for this application.")
        else div(map(seq_len(nrow(docs)), function(i) {
          tags$a(class = "doc-link", href = docs$url[i], target = "_blank",
                 rel = "noopener",
                 strong(docs$docType[i]), " — ", docs$title[i],
                 if (!is.na(docs$docDate[i])) span(class = "text-muted",
                                                   paste0(" (", docs$docDate[i], ")")) else NULL)
        })),
        hr(),
        div(class = "field-label", "Pioneer product"),
        div(class = "field-value",
          if (!is.null(pioneer) && nrow(pioneer) > 0) {
            # Opens the pioneer inside this app. It used to link out to FDA,
            # which cannot address a single product, so the link went to a
            # search page with no mention of the pioneer at all.
            pio_prod <- PRODUCTS |>
              filter(applicationId == pioneer$applicationId) |> slice(1)
            tagList(
              sprintf("Generic of %s (%s). ",
                      if (nrow(pio_prod)) pio_prod$proprietaryName else "an earlier application",
                      fda_app_number(pioneer$applicationNumber)),
              if (nrow(pio_prod))
                tags$a(id = "go_pioneer",
                       href = paste0("#/drug/", pio_prod$proprietaryNameId),
                       sprintf("Open %s", pio_prod$proprietaryName))
              else NULL
            )
          } else span(class = "muted",
                      "This is the pioneer product (no earlier application listed).")
        ),
        div(class = "field-label", "More references"),
        div(class = "field-value", reference_links(ings, sp, flags)),
        div(class = "field-label", "Look this up at FDA"),
        div(class = "field-value",
          "Animal Drugs @ FDA cannot link to a single product, so search it by ",
          "application number: ",
          tags$code(fda_app_number(app$applicationNumber)), " — ",
          tags$a(href = ADAFDA_SEARCH, target = "_blank", rel = "noopener",
                 "open Animal Drugs @ FDA"))
      )),

      # -- guidelines --------------------------------------------------------
      card(card_body(
        h5("Professional guidance"),
        p(class = "text-muted small",
          "Matched on this product's drug class and labeled species. ",
          "These are links to the publishing organization, not a statement ",
          "that a guideline endorses this product."),
        if (nrow(guides) == 0) p(class = "muted", "No mapped guidance for this drug class.")
        else div(map(seq_len(nrow(guides)), function(i) {
          tags$a(class = "doc-link", href = guides$url[i], target = "_blank",
                 rel = "noopener", `data-published` = guides$published[i],
                 strong(guides$organization[i]), " — ", guides$title[i])
        })),
        # Never point to extra-label doses where extra-label use is barred.
        if (!elu_barred)
          tagList(
            hr(),
            p(class = "text-muted small mb-0",
              "For extra-label dosing, consult Plumb's Veterinary Drug Handbook ",
              "or another licensed formulary. This app deliberately does not ",
              "reproduce copyrighted formulary content."))
        else NULL
      ))
    )

    # One entry per species the product is labeled for. A species it is not
    # labeled for shows what `any` shows.
    variants <- function(render) {
      any <- html_of(render("any"))
      own <- map_chr(set_names(unique(sp$speciesGroup)), \(g) html_of(render(g)))
      c(list(any = any), as.list(own[own != any]))
    }

    list(id = pid, name = prod$proprietaryName,
         pre  = html_of(pre),
         dose = variants(dose_card),
         ae   = variants(\(g) adverse_events_ui(ings, sp, g)),
         post = html_of(post))
}

html_of <- function(x) if (is.null(x)) "" else as.character(tagList(x))

# -- monthly update report -----------------------------------------------------

kind_tag <- function(kind) {
  cls <- case_when(
    str_detect(kind, "full approval")  ~ "kind-conv",
    str_detect(kind, "New")            ~ "kind-new",
    str_detect(kind, "withdrawn")      ~ "kind-wd",
    TRUE                               ~ "kind-chg")
  sprintf('<span class="kind-tag %s">%s</span>', cls, kind)
}

update_report <- function() {
  run <- latest_run()
  latest <- if (is.null(run)) UPDATE_LOG[0, ] else
    UPDATE_LOG |> filter(runDate == run$runDate)

  body <- if (nrow(latest) == 0) {
    tagList(
      p(if (is.null(run)) "No refresh has run yet."
        else sprintf("Checked %s. FDA published no changes to drug approvals, statuses or withdrawals since the previous check.",
                     format(run$runDate, "%d %B %Y"))),
      p(class = "text-muted small",
        "This report covers drug changes only.")
    )
  } else {
    tagList(
      p(class = "text-muted small",
        sprintf("Changes FDA published between the previous check and %s.",
                format(run$runDate, "%d %B %Y"))),
      div(style = "overflow-x:auto",
        tags$table(class = "update-tbl",
          tags$thead(tags$tr(
            tags$th("Product"), tags$th("Change"),
            tags$th("Application"), tags$th("Sponsor"))),
          tags$tbody(map(seq_len(nrow(latest)), function(i) {
            tags$tr(
              tags$td(latest$proprietaryName[i]),
              tags$td(HTML(kind_tag(latest$kind[i]))),
              tags$td(latest$applicationNumber[i]),
              tags$td(latest$sponsorName[i]))
          }))
        ))
    )
  }

  # Earlier months, so a missed report is still reachable.
  history <- if (nrow(UPDATE_RUNS) > 1) {
    tagList(
      hr(),
      div(class = "field-label", "Previous checks"),
      div(class = "text-muted small",
        map(seq_len(min(nrow(UPDATE_RUNS), 12))[-1], function(i) {
          r <- UPDATE_RUNS[i, ]
          n <- r$nAdded + r$nChanged + r$nWithdrawn + r$nConverted
          div(sprintf("%s — %s", format(r$runDate, "%d %b %Y"),
                      if (n == 0) "no changes" else sprintf("%d change%s", n,
                        if (n == 1) "" else "s")))
        }))
    )
  } else NULL
  tagList(body, history)
}

# -- results table --------------------------------------------------------------

#' The Status cell: "RX C-III, currently marketed". One string per product.
status_cell <- function(dispensing, schedule, market_status) {
  disp <- paste0(dispensing_badge(dispensing),
                 if (nzchar(schedule)) " " else "", schedule_badge(schedule))
  market <- if (identical(market_status, "Voluntarily withdrawn"))
    '<span class="badge-withdrawn">Withdrawn</span>'
  else htmltools::htmlEscape(if (nzchar(disp)) str_to_lower(market_status) else market_status)
  sprintf('<span class="status-cell">%s%s</span>', disp,
          if (nzchar(disp)) paste0(", ", market) else market)
}

type_cell <- function(v) {
  sprintf('<span class="badge-cat %s">%s</span>', category_class(v), v)
}

