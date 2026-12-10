# survey160r <img src="man/figures/logo.png" align="right" height="139" alt="Survey160 logo" />

[![R-CMD-check](https://github.com/survey160/survey160r/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/survey160/survey160r/actions/workflows/R-CMD-check.yaml)
[![R-universe](https://survey160.r-universe.dev/badges/survey160r)](https://survey160.r-universe.dev/survey160r)

R package for accessing Survey160 campaign data, across these areas:

- **[Disposition screening](#disposition-screening)** -- screen a phone sample against every recipient Survey160 has contacted, dropping numbers already completed, refused, or screened out before you field; roll the same dataset up to funnel rates by carrier or mode.
- **[Disposition paths](#disposition-paths)** -- follow each number's campaigns in order and match sequences (no reply, then engaged, then completed), or measure what happens after a given step.
- **[Completion estimates](#completion-estimates)** -- estimate a planned survey's opt-in and completion rates from its design and sample, size the sample for a target number of completes, and rank or trim a list by each number's chance of completing.
- **[Opt-out screening](#opt-out-screening)** -- screen a phone sample against the opt-out list, flagging numbers that have opted out before you field.
- **[Campaign metrics](#campaign-metrics)** -- download the consolidated per-campaign metrics + recipient-latency projection (`campaign_all.parquet`) with `campaign_metrics_pull()`, read it into analysis-ready cells with `campaign_metrics_records()`, and roll those up to funnel counts and rates by any project dimension with `campaign_metrics_summary()`, or to recipient latency with `campaign_metrics_latency()`.
- **[Delivery errors](#delivery-errors)** -- download the hour-by-hour, fleet-wide live delivery counts (one file per ET day) with `live_metrics_pull()` and roll them up with `live_metrics_error_rates()` to daily and cumulative delivery error rates by carrier, brand, or campaign, with T-Mobile 4780 split out.
- **[Latency analysis](#latency-analysis)** -- compute a per-campaign recipient-latency report from a raw campaign CSV, as an in-memory R object.
- **[Raw data access](#raw-data-access)** -- read campaign results from Google Cloud Storage (`s160_gcs_*`) and trigger fresh exports via the API (`s160_api_*`).

**New here?** Find your task in [Which function do I need?](#which-function-do-i-need) below; to screen a sample before fielding, jump to [Disposition screening](#disposition-screening). First time on this machine, start with [First-time setup](#first-time-setup) -- you need a credential and a bucket grant before any data call works.

## Which function do I need?

| I want to... | Call | Section |
|---|---|---|
| Drop numbers that already completed, refused, or screened out before I field | `disposition_pull()` then `disposition_screen(my_sample, dataset)`, then `subset()` on the appended `n_*` counts | [Disposition screening](#disposition-screening) |
| Skip numbers that never answered three or more campaigns, and send past completers first | `disposition_screen(my_sample, dataset, columns = "history")`, then `subset()` on `history_segment` and `days_since_undeliverable` | [Disposition screening](#disposition-screening) |
| Look up a few numbers' contact history | `disposition_summary(dataset, phones = )` (one row per phone) / `disposition_records(dataset, phones = )` (one row per campaign) | [Disposition screening](#disposition-screening) |
| Funnel rates by carrier, mode, topic, or campaign | `disposition_funnel(dataset, by = "carrier")` | [Disposition screening](#disposition-screening) |
| Follow what each number did campaign after campaign | `disposition_paths()` (one path per phone) / `disposition_steps()` (one row per campaign) | [Disposition paths](#disposition-paths) |
| Count, project by project, the numbers that had been contacted before | `disposition_recontact(dataset, by = c("tracker_client", "tracker_project"))` | [Earlier contact by project](#earlier-contact-by-project) |
| Follow each number period by period (a wave, a week), with its outcome and earlier history | `disposition_periods(dataset, by = "campaign_id")` | [Outcomes by period](#outcomes-by-period) |
| Estimate a planned survey's opt-in and completion rates (reply and engagement on request) from its sample and design, or the sends a target number of completes needs | `completion_model_fit()` (fit from the projection) / `completion_estimate()` (score one survey, with or without a list) / `completion_sample_size()` (sends for a target) | [Completion estimates](#completion-estimates) |
| Rank or trim a sample by each number's chance of completing, before quoting | `completion_model_fit()` then `completion_score(m, my_sample$phone, dataset = dataset, mode = "T2W")`, then sort on `p_complete` | [Completion estimates](#completion-estimates) |
| Drop numbers that opted out | `opt_out_pull()` then `opt_out_screen(my_sample, optout)`, then `subset()` on the appended `opted_out` | [Opt-out screening](#opt-out-screening) |
| Funnel rates across the fleet by registration, brand, client, or mode | `campaign_metrics_pull()` then `campaign_metrics_summary(path, by = )` | [Campaign metrics](#campaign-metrics) |
| Recipient latency across the fleet by the same dimensions | `campaign_metrics_pull()` then `campaign_metrics_latency(path, by = )` | [Campaign metrics](#campaign-metrics) |
| Delivery error rates by carrier and day, daily and cumulative, across every ongoing campaign | `live_metrics_pull()` then `live_metrics_error_rates(paths)` | [Delivery errors](#delivery-errors) |
| See how fast each message followed the last one in a campaign | `latency_run(campaign_id, data)` | [Latency analysis](#latency-analysis) |
| How many recipients reached each question | `question_funnel(data, c("intro", "q1", "close"))` | [Latency analysis](#latency-analysis) |
| Read a campaign's last export | `s160_gcs_campaign_results_read(campaign_id)` | [Raw data access](#raw-data-access) |
| Get an export fresher than the last one on GCS | `s160_api_auth()` then `s160_api_campaign_results(campaign_id)` | [Raw data access](#raw-data-access) |

Every screen appends columns to your sample 1:1 and never drops a row -- you filter on your own rules. Every `*_pull()` downloads once and reuses a local cache (`refresh = TRUE` re-downloads). `?survey160r` lists every function by task from the R console.

## Installation

```r
# From R-universe
install.packages("survey160r", repos = "https://survey160.r-universe.dev")

# From GitHub
install.packages("pak")  # if not already installed
pak::pkg_install("survey160/survey160r")

# Recommended: low-memory, fast disposition screening (used automatically when installed)
install.packages("duckdb")

# Also needed for disposition_steps() / disposition_paths() / disposition_recontact() / disposition_periods()
install.packages(c("DBI", "dbplyr"))
```

With `duckdb` installed, `disposition_screen()` reads only your sample's rows from the projection, a campaign- or date-filtered `disposition_records()` / `disposition_summary()` reads only the matching rows, and `disposition_funnel()` groups inside the scan: each takes seconds and a GB or two of RAM at most, so it runs on a laptop. Without it the readers fall back to loading the whole projection, which needs tens of GB. `disposition_steps()` / `disposition_paths()` / `disposition_recontact()` / `disposition_periods()` require `duckdb`, `DBI` and `dbplyr` (no fallback) and return a lazy table you aggregate with `dplyr` verbs, then `collect()`.

> R-universe rebuilds from `main` and can lag a fresh release by up to ~30 minutes. If a newly added function (for example `disposition_pull()`) is not found after installing from R-universe, get the latest straight from GitHub with the `pak` line above and restart R.

## Try it without credentials

The pure functions run on an in-memory data frame, so you can see the package work before setting up any access. This rolls a two-campaign history up to one row per phone:

```r
library(survey160r)
records <- data.frame(
  phone = c("5551234567", "5551234567", "5559876543"),
  campaign_id = c(101L, 102L, 101L),
  engaged = c(1L, 1L, 0L), opted_in = c(1L, 0L, 0L), completed = c(1L, 0L, 0L),
  web_complete = c(0L, 0L, 0L), refused = c(0L, 1L, 0L), ineligible = c(0L, 0L, 0L),
  terminated = c(0L, 1L, 0L),
  disposition_date = as.Date(c("2026-01-10", "2026-01-20", "2026-01-15"))
)
disposition_summary(records, phones = c("5551234567", "5550000000"))
```

Everything else -- reading GCS, pulling the disposition dataset, the API -- needs the [access below](#first-time-setup).

## Disposition screening

Screen a phone sample against every recipient Survey160 has contacted, dropping numbers already completed, refused, or screened out before you field. Pull the shared dataset once, then screen in place:

```r
library(survey160r)
s160_gcs_init()   # one-time browser sign-in (cached)

my_sample <- data.frame(phone = c("2015550101", "2015550102"))  # your list; extra columns are kept
dataset   <- disposition_pull()                     # nearly 1 GB the first time, then cached
cleaned   <- disposition_screen(my_sample, dataset) # screening columns appended 1:1
# drop already-completed (SMS or web) and every hard stop; blank-phone rows come
# back all-NA and are kept
subset(cleaned, !((n_completed > 0 | n_web_complete > 0) %in% TRUE |
                    (n_terminated > 0 | n_refused > 0 | n_ineligible > 0) %in% TRUE))
```

The appended columns, the `refused` / `ineligible` split and ad-hoc queries are in `?disposition_screen`, `?disposition_summary` and `?disposition_records`.

## Disposition paths

Follow each number's campaigns in order, from the same dataset. `disposition_paths()` spells each phone's campaigns as letters (`"NNEC"`: two non-responses, engaged, completed) and matches sequence patterns; `disposition_steps()` gives one row per campaign with the history up to it, to measure what happens after a given step:

```r
library(survey160r)
library(dplyr)
s160_gcs_init()   # one-time browser sign-in (cached)

dataset <- disposition_pull()

# Numbers that did not answer, later engaged, then completed
disposition_paths(dataset, "N > E|O > C|W") |> filter(matched) |> count() |> collect()
```

Both need `duckdb`, `DBI` and `dbplyr` (see [Installation](#installation)) and return a lazy table: aggregate with `dplyr` verbs, then `collect()`. The pattern syntax, the history columns and the gap limit are in `?disposition_paths` and `?disposition_steps`.

## Earlier contact by project

`disposition_recontact()` puts the campaigns in groups (each campaign, a project, a client) and counts, for every group, its numbers and how many of them another group had contacted before their first send in this one:

```r
library(survey160r)
library(dplyr)

dataset <- disposition_pull()

# This year's projects, against the full history
disposition_recontact(dataset, by = c("tracker_client", "tracker_project"),
                      within = "tracker_client") |>
  filter(first_date >= as.Date("2026-01-01")) |>
  arrange(desc(contacted_before_rate)) |>
  collect()
```

`n_contacted_before` counts the numbers any earlier group contacted and `n_before_same_tracker_client` those an earlier project of the same client contacted. Pass `labels` (a data frame with one row per campaign) to group by your own columns, such as a client name with its spellings merged or a series of waves, and `grain = "phone"` for one row per number and group. It needs `duckdb`, `DBI` and `dbplyr` and returns a lazy table, like the sequence readers. Details are in `?disposition_recontact`.

## Outcomes by period

`disposition_periods()` returns one row per number and period in which it was sent (a period is a campaign, a group of campaigns such as a wave, a week or a month), with the period's outcome (`label`) and the number's history in earlier periods. It is the table to start from when you ask whether what a number did before predicts what it does next. A number has no row for a period it was not sent in; `period_index` says which period each row is.

```r
library(survey160r)
library(dplyr)

dataset <- disposition_pull()

# Waves of your own: one row per campaign, opt-outs attributed to a wave
labels <- data.frame(campaign_id = c(101, 102, 103),
                     wave = c("wave 1", "wave 2", "wave 2"))
periods <- disposition_periods(dataset, by = "wave", labels = labels, period = "group",
                               opt_outs = opt_out_pull(), opt_out_window = c(0, 14),
                               campaign_ids = labels$campaign_id)

# Among numbers with no earlier complete, the outcome by earlier periods sent
periods |>
  filter(prior_completes == 0) |>
  count(prior_periods, label) |>
  collect()
```

Pass `period = "week"` or `"month"` for calendar periods. The history columns (`prior_periods`, `prior_completes`, `prev_label`, `periods_since_last`, ...) follow `period_index`, and agree with `disposition_steps()` when each period is one campaign, the periods do not overlap in time and the rows are dated. `prior_refused`, `prior_terminated` and `prior_ineligible` count earlier periods by stored flag whatever their label, as in `disposition_steps()`. `opted_out` marks the one period of a number whose dates, widened by `opt_out_window`, hold its opt-out date. It needs `duckdb`, `DBI` and `dbplyr` and returns a lazy table, like the sequence readers. Details are in `?disposition_periods`.

## Completion estimates

Estimate a planned survey's opt-in and completion rates from the same dataset, before you quote. Fit the model once, then estimate, size or rank each sample:

```r
library(survey160r)
s160_gcs_init()   # one-time browser sign-in (cached)

dataset <- disposition_pull()
options(survey160r.duckdb_memory = "16GB")   # the fit runs out of memory at the default 4 GB
m <- completion_model_fit(dataset)           # about a minute

my_sample <- read.csv("client_sample.csv", colClasses = c(phone = "character"))
completion_estimate(m, my_sample$phone, mode = "T2W", topic = "Policy", loi = 12,
                    dataset = dataset, start_date = "2026-12-01")           # rates with 50% / 95% bands
completion_sample_size(m, 1200, mode = "T2W", topic = "Policy", loi = 12)   # sends for 1,200 completes
scores <- completion_score(m, my_sample$phone, dataset = dataset, mode = "T2W")  # one score per number
```

The design-only estimate, sizing with a margin, ranking and trimming a list, and how far to trust the bands are in `?completion_estimate`, `?completion_sample_size`, `?completion_score` and `?completion_model_fit`.

## Opt-out screening

Screen a phone sample against the opt-out list, flagging numbers that have opted out before you field. Pull the shared list once, then screen in place:

```r
library(survey160r)
s160_gcs_init()   # one-time browser sign-in (cached)

my_sample <- data.frame(phone = c("2015550101", "2015550102"))  # your list; extra columns are kept
optout    <- opt_out_pull()                       # small download, then cached
cleaned   <- opt_out_screen(my_sample, optout)    # opted_out + opt_out_date appended 1:1
# drop opted-out numbers; blank-phone rows screen to NA and are kept
subset(cleaned, !(opted_out %in% TRUE))
```

The opt-out list lives in the same `s160_disposition_prod` bucket as the disposition dataset, so the same access covers both, and the two screens chain (annotate for opt-out and prior contact, then filter once). Details in `?opt_out_screen`.

## Campaign metrics

Measure the funnel -- sent, engaged, opted in, completed -- across the whole fleet, by registration, brand, client, fielding location, or mode. Pull the consolidated projection once, then roll it up:

```r
library(survey160r)
s160_gcs_init()   # one-time browser sign-in (cached)

path <- campaign_metrics_pull()                        # cached after the first download
campaign_metrics_summary(path, by = "registration_id")
campaign_metrics_summary(path, by = c("brand", "mode"), percent = TRUE)
```

The projection holds counts, not phone numbers, so there is no screen here. To scope a rollup (a date window, a set of campaigns), read the cells with `campaign_metrics_records()`, filter, and pass the frame to `campaign_metrics_summary()`; never sum the raw Parquet yourself, it repeats each count across latency rows. Details in `?campaign_metrics_summary`.

The same cells hold recipient latency: for each question pair (`segment_index`) and threshold (1, 3, 5, 10 minutes), the percent of follow-ups sent within that many minutes of the reply. `campaign_metrics_latency()` rolls them up, weighting each cell by its follow-ups:

```r
campaign_metrics_latency(path, by = "mode", segment_index = 1L, threshold_min = 3L)
```

Details in `?campaign_metrics_latency`.

## Delivery errors

Follow delivery error rates by carrier, day by day and cumulatively, across every ongoing campaign. Pull a range of ET days, then roll them up:

```r
library(survey160r)
s160_gcs_init()   # one-time browser sign-in (cached)

paths <- live_metrics_pull(date_from = "2026-10-01")   # one file per ET day; finished days cached
rates <- live_metrics_error_rates(paths)               # by carrier and day, 4780 split out
subset(rates, carrier == "T-Mobile")
```

Counts are per recipient, once per campaign: each is counted on the day of their first send, under their latest delivery code as of the day's last rewrite, so a rejection a retry delivered by then no longer counts. Details in `?live_metrics_error_rates`.

## Latency analysis

Compute a per-campaign recipient-latency report from a raw campaign CSV, returned as an in-memory R object -- `latency_run()` (the one-campaign runner) or the pure `latency_report()`. Reduce the report to the funnel counts with `latency_funnel()`, or get the per-question reached funnel straight from the export with `question_funnel()`. Details in `?latency_run` and `?latency_report`.

## Raw data access

Two ways in, both returning a campaign's results as a data frame. Authenticate once with `s160_gcs_init()` (see [First-time setup](#first-time-setup)); the API path additionally needs `s160_api_auth()`.

The `s160_gcs_campaign_results_*` functions below are the general-purpose readers (with `destdir` / `filename` control). To feed a [latency report](#latency-analysis), read with `hash = TRUE` (or use `s160_read_csv()` for a local file) -- that stamps the `source_csv_hash` / `source_csv_path` provenance that `latency_run()` records.

### Read the last export from GCS

```r
library(survey160r)
s160_gcs_init()   # browser sign-in on first run, then cached

campaigns   <- s160_gcs_campaign_results_list()             # available campaign ids
campaign_id <- campaigns[1]
df          <- s160_gcs_campaign_results_read(campaign_id)  # results -> data frame
files       <- s160_gcs_campaign_results_files(campaign_id) # files in the campaign folder

# Last export time / size, without downloading:
status <- s160_gcs_campaign_results_status(campaign_id)
status$updated
status$size
```

Every `s160_gcs_campaign_results_*` reader takes `env = "prod"` (default), `"staging"`, or `"dev"`; `s160_datasets()` lists which environments each dataset is available in.

### Trigger a fresh export via the API

When you need data newer than the last GCS export, the API triggers a fresh export, polls until it's ready, and downloads it in one step. `s160_api_auth(env)` authenticates to `"prod"` (default), `"staging"`, or `"dev"` and returns a *connection* that pairs the API URL, bucket, and key so they can't be mismatched; on first run it prompts for any missing credentials and saves them to `~/.Renviron`. Run `s160_datasets()` to see which environments each dataset is available in.

```r
s160_api_auth()                                  # defaults to prod; prompts on first run
df <- s160_api_campaign_results(campaign_id)     # fresh export -> data frame

df <- s160_api_campaign_results(campaign_id, filter_open = TRUE)  # drop open/uncontacted
df <- s160_api_campaign_results(campaign_id, timeout = 600)       # large campaigns (default 300s)
df <- s160_api_campaign_results(campaign_id, destdir = ".")       # keep the CSV, not a temp file
```

Capture the connection to keep prod and staging live in one session -- e.g. to A/B compare the same campaign; each carries its own paired bucket:

```r
prod <- s160_api_auth(env = "prod")
stg  <- s160_api_auth(env = "staging")
df_prod <- s160_api_campaign_results(campaign_id, conn = prod)
df_stg  <- s160_api_campaign_results(campaign_id, conn = stg)
```

A conn-less call uses the most recent `s160_api_auth()`.

## First-time setup

Before any data call works you need, in order:

1. The **OAuth client secret** -- ask your team lead; you paste it in once (below).
2. **Access to the bucket you are reading** -- Storage Object Viewer, granted via the `gcp-campaign-readers` group, on `campaign_results` (raw data / latency), `s160_disposition_prod` (disposition and opt-out screening), or `s160_analytics_prod` (campaign metrics and delivery error rates). Without it, sign-in still succeeds but the first read returns a **403** -- ask a sysadmin to add you.
3. For the API path only: your **API user ID and key** -- also from your team lead.

The rest of this section walks through each.

### GCS (`s160_gcs_init`)

On the first call to `s160_gcs_init()`, you'll be walked through two
one-time steps:

1. **Client secret** -- you'll be prompted to paste the OAuth client
   secret (get it from your team lead). It's saved to `~/.Renviron`
   so you won't be asked again.
2. **Google sign-in** -- a browser window opens for you to sign in
   with your Google account. The token is cached locally so subsequent
   runs authenticate automatically.

You may also be asked to allow OAuth token caching (say yes) and to
install the `httpuv` package for a smoother auth experience (say yes).

Your Google account needs **Storage Object Viewer** permission on the
source bucket (the campaign-results bucket, `s160_disposition_prod` for
disposition and opt-out screening, or `s160_analytics_prod` for campaign
metrics and delivery error rates). Persisting latency outputs (via the consumer
project's fleet runner) additionally needs **Storage Object Creator** on
the destination analytics bucket. Contact a sysadmin if you get 403
errors after authenticating.

### API (`s160_api_auth`)

Credentials live in `~/.Renviron` and are read per environment:

1. **User ID** -- `S160_API_USERID` (shared across environments).
2. **API key** -- a per-environment variable, `S160_<ENV>_API_KEY`:
   `S160_PROD_API_KEY` for prod (falling back to the legacy `S160_API_KEY`
   if unset), `S160_STAGING_API_KEY` for staging, and `S160_DEV_API_KEY`
   for dev.

Any missing value is prompted on the first `s160_api_auth(env)` call for
that environment and saved to `~/.Renviron`, so you won't be asked
again. Get these from your team lead.

## Documentation

- **Function reference:** `?survey160r` (every function by task, the local cache, and the error classes), or `help(package = "survey160r")`. Setup from inside R: `?s160_gcs_init` and `?s160_api_auth`.
- **Changelog:** `NEWS.md` (or `news(package = "survey160r")` after install). Cutting a release: [`RELEASING.md`](RELEASING.md). Project conventions and agent context: `CLAUDE.md`.

## End-to-end testing

Runs against the staging environment with real GCS and API calls.
Requires a cached OAuth token and `S160_API_USERID` +
`S160_STAGING_API_KEY` in `~/.Renviron`.

```bash
make e2e
```

## Troubleshooting

Common symptoms and fixes:

| Symptom | Likely cause | Fix |
|---|---|---|
| `GCS not initialized. Run s160_gcs_init() first.` | A GCS, disposition, or opt-out reader was called before authenticating | Run `s160_gcs_init()` first |
| A **403** after a successful Google sign-in | Your account lacks Storage Object Viewer on that bucket | Ask a sysadmin to add you to `gcp-campaign-readers` for the bucket (see [First-time setup](#first-time-setup)) |
| `could not find function "disposition_pull"` | R-universe has not rebuilt the latest release yet | Install from GitHub (`pak::pkg_install("survey160/survey160r")`), then restart R |
| `disposition_pull()` returns data you know is out of date | It reused a cached copy | Re-download with `disposition_pull(refresh = TRUE)` |
| `argument(s) not accepted by the CSV reader (data.table::fread): filter_open` | The argument belongs to a different function (e.g. `filter_open` is on `s160_api_campaign_results()`, not `s160_gcs_campaign_results_read()`) | Move it to the right function, or drop it |
| A `date_from` / `date_to` filter drops more rows than expected | A row whose `disposition_date` is `NA` (never populated for that campaign) is dropped by any date bound | Expected -- only dated rows match a date filter; omit the bound to keep undated rows |
| The browser never opens on `s160_gcs_init()` | R has no default browser (a server, a container, some IDE sessions) | `options(browser = "xdg-open")` (or a browser path) and retry, or `s160_gcs_init(adc = TRUE)` after `gcloud auth application-default login` |
| `disposition_pull(env = "staging")` (or `opt_out_pull`, `campaign_metrics_pull`, `live_metrics_pull`) errors with no staging tier | Those datasets exist only for `prod` and `dev`; staging sends fold into prod | Use `env = "prod"`; `s160_datasets()` lists every dataset's environments |
| `live_metrics_pull()` says `no file for` today, or the last two days' rates change between pulls | Today's file is first written at 4pm ET, and each run (4pm and 9pm ET) rewrites today and yesterday with the latest delivery codes | Expected -- read the last two days as provisional, or end the range at `date_to = as.Date(format(Sys.time() - 3 * 3600, tz = "America/New_York")) - 2` (ET date, 03:00 cutoff) for final days only |
| `disposition_steps()` / `disposition_paths()` / `disposition_recontact()` / `disposition_periods()` say a package is missing | These readers need `duckdb`, `DBI` and `dbplyr`, with no in-R fallback | `install.packages(c("duckdb", "DBI", "dbplyr"))` and restart R |
| A screen or filter is slow and R's memory balloons | `duckdb` is not installed, so the reader loads the whole projection | `install.packages("duckdb")`; the readers use it automatically |
| `Using cached disposition projection (12 days old): ...` and you want today's | A cache hit never checks GCS | `disposition_pull(refresh = TRUE)`; same `refresh = TRUE` on the other pulls |

Every error names the function, what it received, and the next step; a script
can catch one by class (`s160_not_initialized`, `s160_not_found`, ...) -- see
the "Errors and messages" section of `?survey160r`.

Reset credentials (edit `~/.Renviron`, remove the relevant line, restart R):

```r
file.edit("~/.Renviron")
# S160_GCS_CLIENT_SECRET  -- GCS OAuth client secret
# S160_API_USERID         -- API user ID (all environments)
# S160_PROD_API_KEY       -- prod API key (or legacy S160_API_KEY)
# S160_STAGING_API_KEY    -- staging API key
```

Clear cached OAuth tokens:

```r
gargle::gargle_oauth_sitrep()  # list cached tokens and their location
# delete the cache directory shown above, then restart R
```

Clear the downloaded datasets (the disposition projection, opt-out list, campaign-metrics projection, and live-metrics day files all cache here; the next `*_pull()` re-downloads):

```r
cache <- tools::R_user_dir("survey160r", "cache")
list.files(cache)          # what is cached
unlink(cache, recursive = TRUE)
```

## License

MIT
