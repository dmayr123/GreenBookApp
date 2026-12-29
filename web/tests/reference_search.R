# Reference search results from R/search.R, and the results-table cells from
# the running Shiny app.   Rscript web/tests/reference_search.R
suppressPackageStartupMessages(source("app/global.R", encoding = "UTF-8"))
root <- getwd(); set.seed(1)
idx <- SEARCH_INDEX
names_ <- unique(idx$proprietaryName)
ings <- unique(unlist(strsplit(coalesce(idx$ingredients, ""), ";\\s*"))); ings <- ings[nzchar(ings)]
cut <- function(x) substr(x, 1, sample(2:6, length(x), TRUE))
words <- c("", " ", "-", "CA-1", "-CA-1", "CA1", "ca 1", "fluralaner cattle", "fluralaner, cattle",
           "141-262", "141262", "zzzz", "(", ".*", "®", "é", "penicillin g", "rx", "Canalevia", "MWI",
           "mastitis", "dogs heartworm", "  Rimadyl  ", "500 mg")
q <- unique(c(words, names_, ings, cut(sample(names_, 300)), cut(sample(ings, 200)),
              paste(sample(ings, 300, TRUE), sample(SPECIES_GROUPS$label, 300, TRUE)),
              paste(sample(coalesce(idx$sponsorName, ""), 150), sample(ings, 150, TRUE)),
              sample(idx$applicationNumber, 200)))
cases <- lapply(q, function(x) list(query = x, species = "any", cats = CATEGORIES, deep = FALSE, withdrawn = FALSE))
# The same searches under random filters.
cases <- c(cases, lapply(sample(q, 1200), function(x) list(
  query = x, species = sample(c("any", SPECIES_GROUPS$group), 1),
  cats = sample(CATEGORIES, sample(length(CATEGORIES), 1)),
  deep = runif(1) < .5, withdrawn = runif(1) < .5)))
for (g in SPECIES_GROUPS$group) for (w in c(TRUE, FALSE)) for (ct in CATEGORIES)
  cases[[length(cases) + 1]] <- list(query = "", species = g, cats = ct, deep = FALSE, withdrawn = w)
cases <- lapply(cases, function(k) {
  r <- search_drugs(idx, k$query, k$deep, k$species, k$cats, k$withdrawn)
  k$cats <- I(k$cats); k$ids <- I(r$proprietaryNameId); k
})
library(shiny)
tab <- NULL
testServer("app", {
  # Twice: the app ignores the first value an input reports.
  session$setInputs(withdrawn = FALSE); session$setInputs(withdrawn = TRUE); session$elapse(1000)
  stopifnot(nrow(hits()) == sum(!is.na(SEARCH_INDEX$category)))
  tab <<- output$results
})
setwd(root); dir.create("web/tests/ref", showWarnings = FALSE)
put <- function(x, f) { con <- file(f, "wb"); writeLines(enc2utf8(x), con, useBytes = TRUE); close(con) }
put(jsonlite::toJSON(cases, auto_unbox = TRUE), "web/tests/ref/search.json")
put(as.character(tab), "web/tests/ref/table.json")
cat(length(cases), "searches\n")
