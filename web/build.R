# ---------------------------------------------------------------------------
# build.R -- build the plain web version of the site into web/dist/
#
# Every drug page is rendered here, in R, by web/pages.R. Visitors download
# finished HTML and a search list instead of the R runtime.
#
# Run from the project root:  Rscript web/build.R
# ---------------------------------------------------------------------------

stopifnot(dir.exists("R"), dir.exists("app"), dir.exists("data/processed"))
DIST <- "web/dist"
OUT  <- "web/.dist-new"   # swapped in at the end, so a failed build changes nothing

# Stop with the reason. On GitHub it is also shown on the run's summary page,
# where it can be read without opening the log.
fail <- function(...) {
  msg <- paste0(...)
  if (nzchar(Sys.getenv("GITHUB_ACTIONS")))
    cat("::error title=Site build stopped::", gsub("\n", "%0A", msg), "\n", sep = "")
  stop(msg, call. = FALSE)
}

# -- refuse to publish with a table missing ----------------------------------
#
# global.R copes with a missing optional table by carrying on without it. On a
# published page that would look like "no recalls" or "no safety notes", so
# here every table has to be present and non-empty.
REQUIRED <- c("search_index", "products", "applications", "dosing", "product_species",
              "documents", "ingredients", "ingredient_classes", "label_links",
              "availability", "availability_meta", "drug_flags", "safety_alerts",
              "safety_alerts_meta")
# NDC codes and adverse events come from outside services that must not block
# publishing (see the workflow); without them the page says so or omits the card.
OPTIONAL <- c("ndc", "adverse_events", "adverse_events_index", "update_runs")
rows <- vapply(c(REQUIRED, OPTIONAL), function(t) {
  f <- file.path("data/processed", paste0(t, ".rds"))
  if (file.exists(f)) nrow(readRDS(f)) else 0L
}, 0L)
empty <- names(rows)[rows == 0]
if (any(empty %in% REQUIRED)) {
  fail("Refusing to build, missing or empty: ",
       paste(intersect(empty, REQUIRED), collapse = ", "))
}
if (length(empty)) message("Building without: ", paste(empty, collapse = ", "))

setup <- function() suppressPackageStartupMessages({
  source("app/global.R", encoding = "UTF-8")
  source("web/pages.R", encoding = "UTF-8")
  # FDA sometimes drops an application but leaves its products behind. With no
  # application there is no status, sponsor or type to show, and the Shiny app
  # never lists them either (its type filter excludes them).
  NO_APPLICATION <<- PRODUCTS |> filter(!applicationId %in% APPLICATIONS$applicationId)
  gone <- NO_APPLICATION$proprietaryNameId
  PRODUCTS     <<- PRODUCTS     |> filter(!proprietaryNameId %in% gone)
  SEARCH_INDEX <<- SEARCH_INDEX |> filter(!proprietaryNameId %in% gone)
  SPECIES      <<- SPECIES      |> filter(!proprietaryNameId %in% gone)
  SPECIES_TILES <<- species_tile_counts()
})
setup()
if (nrow(NO_APPLICATION)) {
  message("Left out, no application record at FDA: ",
          paste(NO_APPLICATION$proprietaryName, collapse = "; "))
}
# A few is normal. Many means the applications table itself is damaged.
if (nrow(NO_APPLICATION) > 20) {
  fail("Refusing to build: ", nrow(NO_APPLICATION), " products have no application record.")
}
stopifnot(!anyDuplicated(PRODUCTS$proprietaryNameId),
          setequal(PRODUCTS$proprietaryNameId, SEARCH_INDEX$proprietaryNameId))

unlink(OUT, recursive = TRUE)
dir.create(file.path(OUT, "data", "drugs"), recursive = TRUE)
put <- function(text, f) {
  con <- file(file.path(OUT, f), "wb"); on.exit(close(con))
  writeLines(enc2utf8(text), con, useBytes = TRUE)
}
put_json <- function(x, f, ...) put(jsonlite::toJSON(x, auto_unbox = TRUE, na = "null", ...), f)

# -- drug pages ----------------------------------------------------------------
n_work <- max(1, min(10, parallel::detectCores() - 2))
message("Rendering ", nrow(PRODUCTS), " drug pages on ", n_work, " workers ...")
cl <- parallel::makePSOCKcluster(n_work)
parallel::clusterExport(cl, c("setup", "OUT", "put", "put_json"))
invisible(parallel::clusterEvalQ(cl, { setup(); NULL }))
problems <- unlist(parallel::parLapplyLB(cl, PRODUCTS$proprietaryNameId, function(pid) {
  tryCatch({
    p <- drug_page(pid)
    put_json(p, paste0("data/drugs/", pid, ".json"))
    # The name must be on the page: catches a page rendered from nothing.
    if (!grepl(htmltools::htmlEscape(p$name), p$pre, fixed = TRUE) || !nzchar(p$dose$any))
      stop("page is incomplete")
    NULL
  }, error = function(e) paste0("product ", pid, ": ", conditionMessage(e)))
}, chunk.size = 40))
parallel::stopCluster(cl)
if (length(problems)) {
  fail(length(problems), " drug pages did not render:\n", paste(head(problems, 10), collapse = "\n"))
}
if (length(list.files(file.path(OUT, "data", "drugs"))) != nrow(PRODUCTS)) {
  fail("Some drug pages were not written.")
}

# -- search list ---------------------------------------------------------------
# In name order, sorted the way search_drugs() sorts, so app.js only has to
# sort by score.
s <- arrange(SEARCH_INDEX, proprietaryName)
status <- mapply(status_cell, coalesce(s$dispensingStatus, ""),
                 coalesce(unname(CONTROLLED_BADGE[as.character(s$proprietaryNameId)]), ""),
                 s$marketStatus, USE.NAMES = FALSE)
types <- unique(s$category); markets <- unique(s$marketStatus); statuses <- unique(status)
code <- function(x, levels) I(match(x, levels) - 1L)
txt  <- function(x) I(coalesce(as.character(x), ""))

put_json(list(
  n = nrow(s),
  types = I(types), typeHtml = I(type_cell(types)), markets = I(markets), statusHtml = I(statuses),
  id = I(s$proprietaryNameId), name = txt(s$proprietaryName), ingredients = txt(s$ingredients),
  type = code(s$category, types), market = code(s$marketStatus, markets),
  status = code(status, statuses), labeler = txt(s$sponsorName), form = txt(s$doseFormName),
  species = txt(s$speciesList), application = I(s$applicationNumber),
  groups = txt(s$speciesGroups),
  withdrawn = I(as.integer(s$marketStatus == "Voluntarily withdrawn")),
  searchKey = txt(s$searchKey), nameKey = txt(s$nameKey), ingKey = txt(s$ingKey),
  appKey = txt(s$appKey)), "data/search.json")
put_json(txt(s$searchKeyWide), "data/search-wide.json")

# -- page shell ----------------------------------------------------------------
boot <- Filter(function(d) d$name == "bootstrap",
               bslib::bs_theme_dependencies(bs_theme(version = 5)))[[1]]
css <- file.path(boot$src$file, unlist(boot$stylesheet))
stopifnot(length(css) == 1, file.copy(css, file.path(OUT, "bootstrap.min.css")))
file.copy(c("web/app.js", "web/style.css", "web/favicon.svg", "web/manifest.webmanifest",
            "web/shinylive-sw.js"), OUT)

options_html <- c('<option value="any">Any species</option>',
  sprintf('<option value="%s">%s</option>', SPECIES_GROUPS$group,
          htmltools::htmlEscape(SPECIES_GROUPS$label)))
boxes_html <- sprintf(paste0('<div class="form-check form-check-inline"><input class="form-check-input" ',
  'type="checkbox" name="cats" id="cat%d" value="%s" checked><label class="form-check-label" ',
  'for="cat%d">%s</label></div>'), seq_along(CATEGORIES), CATEGORIES, seq_along(CATEGORIES), CATEGORIES)

page <- paste(readLines("web/index.template.html", encoding = "UTF-8"), collapse = "\n")
fill <- c(VERSION = format(Sys.time(), "%Y%m%d%H%M%S", tz = "UTC"),
          STALE_DAYS = AVAILABILITY_STALE_DAYS, GUIDELINE_YEARS = GUIDELINE_MAX_AGE_YEARS,
          HOME = html_of(home_ui()), UPDATE_REPORT = html_of(update_report()),
          SPECIES_OPTIONS = paste(options_html, collapse = ""),
          CATEGORY_BOXES = paste(boxes_html, collapse = "\n"))
for (k in names(fill)) page <- gsub(paste0("{{", k, "}}"), fill[[k]], page, fixed = TRUE)
stopifnot(!grepl("{{", page, fixed = TRUE))
put(page, "index.html")
put("", ".nojekyll")

size <- sum(file.size(list.files(OUT, recursive = TRUE, full.names = TRUE)))
unlink(DIST, recursive = TRUE)
stopifnot(file.rename(OUT, DIST))
message(sprintf("Built %s: %d drug pages, %.1f MB in all.", DIST, nrow(PRODUCTS), size / 1e6))
