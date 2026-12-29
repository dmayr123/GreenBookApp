# CLAUDE.md — Green Book Drug Finder

Project memory for Claude Code. It summarizes the past Claude Code sessions on
this project. Items are tagged with the session they came from:

| Tag | Session date | Topic |
| --- | --- | --- |
| **[S1 2026-09-18]** | 18 Sep 2026 | Shortage alerts, Rx/OTC badges, then safety/regulatory flags, recalls, letters, adverse events |
| **[S2 2026-11-19]** | 19 Nov 2026 | GitHub disabling the scheduled workflow for inactivity; keepalive job |
| **[S3 2026-11-29]** | 29 Nov 2026 | Project overview; this file |
| **[git 2026-09-04…08]** | 4–8 Sep 2026 | The original build. There are no session transcripts for it, so these items come from commit messages only |

`README.md` is the full technical reference. This file records *why* things
are the way they are and what is still open.

## What the project is

An R/Shiny dashboard over FDA's Approved Animal Drug Products (the Green Book),
for practicing veterinarians. Data comes from the Animal Drugs @ FDA REST API
and is published as a static site of pre-rendered pages on GitHub Pages
(`dmayr123/GreenBookApp`, https://dmayr123.github.io/GreenBookApp/). The
pipeline is the numbered scripts in `R/` (`01`–`08`); the app is `app/`.

## Key decisions

- **Static shinylive site on GitHub Pages instead of a hosted R server.** Free
  and has no usage limits, but the first visit is slow, so there is a
  first-load notice. The built site is uploaded as a Pages artifact and never
  committed (`docs/` and `build/` are gitignored). *[git 2026-09-04…07]*
- **Nothing generated is pushed back to the repo by CI.** Data tables are
  cached between workflow runs instead. *[git 2026-09; see S2 for the side
  effect]*
- **The app reads RDS, not parquet.** One `arrow` reference put the arrow
  WebAssembly build into every visitor's download. Switching to RDS cut the
  data payload from 3.6 MB to 1.15 MB and the site from 106 MB to 68 MB.
  *[git 2026-09-07]*
- **The shinylive `/edit/` code editor is removed.** This is a clinical
  reference, and an editable view invites someone to alter a dose and
  screenshot it. *[git 2026-09-07]*
- **No Plumb's or other commercial formulary content. FDA-labeled use only, no
  extra-label dosing.** *[git 2026-09]*
- **Distributor backorder data is left out.** Covetrus, MWI, Patterson etc.
  show stock only behind clinic logins and their terms forbid scraping. Retail
  sites (Chewy, Valley Vet) are also excluded. The user chose to defer
  distributor data; if it is added later, it should come from a partnership or
  feed, or from a curated CSV. *[S1 2026-09-18]*
- **Shortage data is refreshed weekly, not just monthly.** This was the
  user's request. A Monday 11:00 UTC cron re-runs only the FDA list checks and
  rebuilds the site from cached tables. The full Green Book crawl and the
  monthly issue/email stay on the 6th. *[S1 2026-09-18]*
- **Backorder status goes at the top of the drug page, not in the results
  table**, as a "!" alert: red for a shortage, amber for discontinued. A
  product on neither list gets a quiet "not listed · checked [date]" line. The
  line also says distributor backorders aren't included, because "not listed"
  is not "in stock". *[S1 2026-09-18]*
- **Rx/OTC goes in the Status column**, e.g. "**RX**, currently marketed", with
  RX on a red background (the user's request). OTC is violet, VFD orange and
  RX/OTC grey. The **Withdrawn badge changed from red to slate grey** so it
  doesn't clash with RX. *[S1 2026-09-18]*
- **All nine suggested safety/reference features were approved and built:**
  - Food-animal ELU prohibition (21 CFR 530.41)
  - DEA schedule
  - openFDA adverse events
  - FDA recalls and Dear Veterinarian letters
  - FARAD links
  - MDR1 caution
  - Medically important antimicrobial / GFI #263
  - Human drug shortages
  - Merck Veterinary Manual links

  *[S1 2026-09-18]*
- **Lists that rarely change are curated CSVs in `data/reference/`, not
  scrapes.** Each one is transcribed from its primary source: the eCFR text,
  DEA's list and 21 CFR 1308, the WSU MDR1 pages, FDA's antimicrobial sales
  report table, and FDA's GFI #263 list. *[S1 2026-09-18]*
- **WSU MDR1 lists are linked as the source, not copied wholesale.**
  *[S1 2026-09-18]*

## Methods and analysis choices

- **Conditional approvals are detected from three signals, not FDA's type
  field.** FDA mistypes 4 of 11 as `N`. Detection unions the `-CA1` suffix,
  "conditionally approved" in FDA's text, and `applicationType == "C"`.
  *[git 2026-09-04]*
- **Label links are ranked**: manufacturer site, then SPL, then other FDA
  labeling, then FOI summary, then DailyMed search. Actual labeling is ranked
  above the FOI summary. Labels are matched by application number, and the
  labeler must be the sponsor. *[git 2026-09-07]*
- **Links are checked by page content, not HTTP status.** A lapsed IVETF
  domain returned 200 while showing a parked page. *[git 2026-09-04]*
- **Guidelines older than 15 years are dropped at app load time**
  (`GUIDELINE_MAX_AGE_YEARS`). *[git / README]*
- **Shortage matching (`R/05_availability.R`).** FDA's shortage and
  discontinued tables carry application numbers, so matching is exact. When
  one application covers several products, it is narrowed by product name:
  Estrumate is flagged, Heifex is not. Entries with no application number
  fall back to product name plus sponsor. *[S1 2026-09-18]*
- **Human shortages (openFDA) are matched by active ingredient.** A product
  matches only if it contains *every* ingredient of the shortage, and
  medicated feeds are skipped. These show as a quiet note, not an alert.
  *[S1 2026-09-18]*
- **Ingredient matching uses a base name with salts stripped**
  (`ingredient_base()` in `R/drug_classes.R`): "Butorphanol Tartrate" becomes
  "butorphanol". "Acid" is kept when it names the drug. *[S1 2026-09-18]*
- **DEA rules** *[S1 2026-09-18]*:
  - Pentobarbital/secobarbital combined with a non-controlled ingredient is
    C-III; alone it is C-II.
  - FDA-approved cattle anabolic steroid implants are exempt (21 CFR 1308.26),
    so they get a note, not a badge.
  - Xylazine is not federally scheduled. Add one CSV line if the Combating
    Illicit Xylazine Act passes.
  - Diprenorphine is not scheduled. M50-50 was wrongly inheriting C-II from M99
    Etorphine on the same application; a product whose name names its own
    ingredient is now matched on that ingredient only.
- **MDR1** *[S1 2026-09-18]*:
  - Shown on dog/cat-labeled products.
  - Livestock ivermectin/moxidectin gets "Not a dog formulation". FDA's record
    for Ivomec Injection for Cattle lists dogs, which had wrongly made it "safe
    at label doses".
  - Heartgard, Interceptor and ProHeart keep "safe at label doses".
- **Antimicrobials** *[S1 2026-09-18]*:
  - Classes come from FDA's table: 12 medically important, 7 not (ionophores,
    pleuromutilins, bacitracin, carbadox…).
  - The GFI #263 list is finished, so it is a static CSV.
  - **18 products that went Rx in June 2023 still say "OTC" in FDA's own
    data**, and the app adds a note on those.
- **Recalls and letters are matched by name, since neither source has
  application numbers** *[S1 2026-09-18]*:
  - A recall needs the firm to match the sponsor *and* the recall to name the
    product or its ingredient.
  - A letter matches on brand name, or on every ingredient its title names.
  - Generic-ingredient trade names and brand-family words (e.g. "MoorMan's")
    don't count as brand names. A MoorMan's mineral-feed recall falsely matched
    Mintrate blocks until this was fixed.
- **Adverse events (openFDA)** *[S1 2026-09-18]*:
  - Queries use the base ingredient name, per labeled species, and return the
    top 8 signs.
  - Without an API key the limit is 1,000 requests a day, against about 1,200
    for a full refresh. Each run spends at most 900 on the stalest
    ingredients, and an ingredient is re-fetched only after 28 days.
  - The drug page states that a report is not proof the drug caused the sign.
- **The weekly check fails loudly.** If FDA changes a page layout and a scrape
  returns nothing, the script stops and the previous list stays. The workflow
  files a `shortage-check` issue, and the drug page warns once data is more
  than 2 weeks old. *[S1 2026-09-18]*

## Problems solved

- **The monthly update history on the home page reset on every GitHub run.**
  Caching the data tables between runs fixed it. *[S1 2026-09-18]*
- **Stray spaces in rendered text** ("Sponsor ,", "2026 .", "dogs , from") and
  a **clipped Status column** once it held two badges. Fixed and checked in the
  browser. *[S1 2026-09-18]*
- **"None of the changes are on the website."** The deploy had worked; the
  browser was showing a cached copy of the shinylive app. The fix is a hard
  refresh (Ctrl+Shift+R) or a private window, and checking the Librela page.
  *[S1 2026-09-18]*
- **GitHub warned the scheduled workflow would be disabled.** GitHub turns off
  `schedule:` triggers after 60 days without repository activity. Workflow
  runs and Pages deploys don't count, and the workflow pushes nothing, so the
  repo looked idle since 18 Sep. A `keepalive` job was added to
  `update-and-deploy.yml`. *[S2 2026-11-19]*
  - It writes `.github/last-activity.txt` and pushes it with `[skip ci]`.
    On 2026-11-29 this was narrowed to the monthly run (cron `0 6 6 * *`) plus
    manual runs, about one commit a month. Weekly runs skip it so the history
    stays quiet. The file is outside the push path filter, so
    the push can't loop.
  - It runs with `always()`, so a failed scrape still counts as activity.
  - `contents: write` is scoped to that job.
  - It uses the `KEEPALIVE_TOKEN` secret (a fine-grained PAT) if present, so the
    commit is the owner's, and falls back to `GITHUB_TOKEN`. It is undocumented
    whether bot commits reset the timer.
  - The third-party `keepalive-workflow` action was avoided because GitHub
    disabled it.
- **Earlier fixes from git history** *[git 2026-09-04…08]*:
  - `lessThanEqualTo`/`greaterThanEqualTo` decoded in dose text
  - The web font that crashed the browser build was removed
  - A syntax error shipped a blank page, so the build now requires every file
    to parse
  - Data compressed with gzip instead of xz
  - The loading notice can no longer cover a working app
  - Enter-to-search fixed
  - Search state kept across navigation

## Current status (as of 2026-11-29)

- `main` at `f4503f0` (18 Sep): all S1 features are committed, pushed and
  live, confirmed on the live site in S1.
- Latest FDA changelog in the repo: **2026-10-06** (2 new applications:
  MULTIMIN Selenium Free and a Cronus florfenicol/flunixin generic). That file
  is untracked locally.
- **The keepalive job was committed and pushed on 2026-11-29**, changed to
  run monthly. It was left uncommitted at the end of S2, and there had been
  no commit since 18 Sep, so the scheduled runs may have been disabled before
  this push. *[S3 2026-11-29]*
- Adverse-event coverage after the first local run was 366 of 415 ingredients;
  weekly runs fill in the rest. *[S1 2026-09-18]*
- `.claude/launch.json` (local preview config, port 7793) is deliberately kept
  out of commits.

## Open next steps

1. ~~Commit and push the keepalive job~~. Done 2026-11-29, monthly only.
2. **Re-enable the workflow if GitHub already disabled it:** use the "Enable
   workflow" button on the Actions tab. *[S2 2026-11-19]*
3. **Add the `KEEPALIVE_TOKEN` repository secret**: a fine-grained PAT for this
   repo only, with Contents read/write and a long expiry. *[S2 2026-11-19]*
4. **Optional: add the `OPENFDA_API_KEY` secret** so adverse events refresh
   fully in one run. *[S1 2026-09-18]*
5. **Fix the local monthly task's R path.** `scripts/update_greenbook.cmd`
   and `.claude/launch.json` hard-code `R-4.5.2`, but this machine now has only
   `R-4.6.2`. There is no `logs/update_2026-11.log`, and the
   "GreenBook Monthly Update" scheduled task was not found on this machine
   (the project appears to have moved user profiles). Re-register the task or
   rely on GitHub Actions only. *[S3 2026-11-29]*
6. **Decide whether to commit `data/changelog/2026-10-06.md`.** It is still
   untracked. *[S3 2026-11-29]*
7. **Watch the regulatory CSVs.** Update `controlled_substances.csv` if
   xylazine becomes C-III. *[S1 2026-09-18]*
8. **Ideas deferred, not rejected** *[S1 2026-09-18]*:
   - Distributor backorder data (partnership or curated CSV)
   - FDA compounding bulk-substance list (GFI #256)
   - FDA's Index of Legally Marketed Unapproved New Animal Drugs for Minor
     Species
9. **Not yet done:** a full local static-site build after the S1 changes (CI
   built it successfully). *[S1 2026-09-18]*

## Published site: plain web version

- The live site is built from `web/`, switched from shinylive at the user's
  request on 2026-12-28 because the first load was too slow. Drug pages are
  rendered in R at build time (`web/pages.R`); JavaScript only searches and
  navigates. See `web/README.md`. *[S4 2026-12-28]*
- **To change the live site, edit `web/pages.R`, not `app/app.R`.** Search rules
  are in both `R/search.R` and `web/app.js`. `app/global.R` and `R/` feed both.
- `web/tests/` compares it with the Shiny app: all 2,876 products and 5,543
  searches matched before the switch. *[S4 2026-12-28]*
- shinylive notes elsewhere in this file describe the earlier site. Its build
  script is kept as the way back.
- `web/shinylive-sw.js` clears the old site out of returning visitors'
  browsers. Keep it.

## Working conventions for Claude in this repo

- Run R with the full path (`C:\Program Files\R\R-<version>\bin\Rscript.exe`);
  `Rscript` is not on PATH.
- Verify UI changes in the browser preview (`greenbook-shiny` in
  `.claude/launch.json`) before reporting them done.
- When adding a package to the app, check that it doesn't bloat the shinylive
  bundle (`docs/shinylive/webr/packages/`).
- Commit only when the user asks. Leave `.claude/` out of commits.
