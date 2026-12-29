# Plain web version of the Green Book Drug Finder

**Status: this is the live site**, switched from shinylive on 2026-12-28.

The earlier site sent every visitor the R runtime (roughly 55 MB). This version
runs the same R page code once, at build time, and sends finished pages: about
0.2 MB on the first visit and about 4 KB per drug page.

| File | What it does |
| --- | --- |
| `pages.R` | The HTML of every page, in R. Copied from `app/app.R`. **Edit wording and layout here.** |
| `build.R` | Renders every drug page and the search list into `web/dist/`. Stops if any data table is missing or empty. |
| `app.js` | Search, filters, navigation, and the two date rules (stale shortage check, 15-year guideline limit). Mirrors `R/search.R`. |
| `style.css` | The app's stylesheet plus a few additions. |
| `index.template.html` | Page shell. |
| `shinylive-sw.js` | Removes the old app's saved files from returning visitors' browsers. Keep it published. |
| `tests/` | Comparison with the real Shiny app. |

## Build and preview

    Rscript web/build.R
    Rscript -e "httpuv::runStaticServer('web/dist')"

Opening `index.html` by double-clicking does not work; browsers block data
loading from plain files.

## Compare with the Shiny app

    Rscript web/tests/reference_search.R
    Rscript web/tests/reference_pages.R <shard> <shards> now     # also: fresh, later

Shards can run at the same time. Then serve `web/`, open `/dist/`, load
`/tests/compare.js` and call `GBTest.search()`, `GBTest.table()` and
`GBTest.pages(mode, shard)`. `app/` and `web/pages.R` hold two copies of the
page code, so rerun this after changing either.

## Going back to the shinylive site

Revert the commit that switched `.github/workflows/update-and-deploy.yml`. The
address stays the same.
