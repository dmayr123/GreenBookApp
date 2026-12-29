# Reference copies of the drug pages, produced by running the real Shiny app
# (app/app.R) and reading what it puts on screen. compare.js checks the web
# version against them.
#
#   Rscript web/tests/reference_pages.R <shard> <shards> <mode>
#
# mode "now":   every product, for "any" species and each labeled species
# mode "fresh": every product, on a day when the shortage check is recent
# mode "later": some products in 2032, when dated guidelines have expired
# One extra species a product is NOT labeled for is included in "now".
arg <- commandArgs(TRUE); shard <- as.integer(arg[1]); shards <- as.integer(arg[2]); mode <- arg[3]
suppressPackageStartupMessages(library(shiny))
root <- getwd()
checked <- min(readRDS("data/processed/availability_meta.rds")$checkedDate)
today <- switch(mode, now = base::Sys.Date(), fresh = checked + 2, later = as.Date("2032-01-01"))
assign("Sys.Date", function() today, envir = globalenv())   # the app looks here first

sp  <- readRDS("data/processed/product_species.rds")
prod <- readRDS("data/processed/products.rds")   # build.R leaves out products with no application
ids <- sort(prod$proprietaryNameId[prod$applicationId %in% readRDS("data/processed/applications.rds")$applicationId])
if (mode == "later") ids <- ids[seq(1, length(ids), by = 20)]
ids <- ids[seq_along(ids) %% shards == shard - 1]
own <- unique(sp[sp$proprietaryNameId %in% ids, c("proprietaryNameId", "speciesGroup")])
jobs <- list(any = ids)
if (mode == "now") {
  for (g in sort(unique(own$speciesGroup))) jobs[[g]] <- own$proprietaryNameId[own$speciesGroup == g]
  not_bees <- setdiff(ids, own$proprietaryNameId[own$speciesGroup == "honeybees"])
  jobs$honeybees <- c(jobs$honeybees, not_bees[seq(1, length(not_bees), by = 10)])
}

out <- list()
testServer("app", {
  for (g in names(jobs)) {
    session$setInputs(species_sel = g)
    for (id in jobs[[g]]) {
      session$setInputs(row_clicked = id)
      stopifnot(selected() == id, species() == g)
      out[[length(out) + 1]] <<- list(id = id, species = g, html = as.character(output$detail$html))
    }
  }
})
setwd(root); dir.create("web/tests/ref", showWarnings = FALSE)
f <- sprintf("web/tests/ref/pages-%s-%d.json", mode, shard)
con <- file(f, "wb")
writeLines(enc2utf8(jsonlite::toJSON(list(today = format(today), pages = out), auto_unbox = TRUE)), con, useBytes = TRUE)
close(con)
cat(f, length(out), "pages\n")
