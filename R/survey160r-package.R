#' survey160r: R Client for Survey160 Data
#'
#' @description
#' Access Survey160 campaign data from R. The \code{s160_*} functions reach
#' Survey160's own systems -- Google Cloud Storage, the Survey160 API, and raw
#' campaign-export CSVs. The rest work on what those return or on datasets
#' survey160r produces: \strong{latency} reports, \strong{disposition} and
#' \strong{opt-out} screening of phone samples, each number's \strong{disposition
#' paths}, \strong{completion estimates}, \strong{campaign metrics}, and
#' \strong{delivery error rates}.
#' Every function, grouped by task, is listed below; each function's help
#' page has the details and examples.
#'
#' @section First-time setup:
#' Functions that touch Survey160 data need a one-time sign-in:
#' \itemize{
#'   \item \code{\link{s160_gcs_init}} -- authenticate to Google Cloud Storage
#'     (a browser sign-in on first run, then cached; \code{adc = TRUE} for a
#'     non-interactive run). Needed to read campaign exports and to download
#'     the disposition dataset, the opt-out list, the campaign-metrics
#'     projection and the live delivery metrics (a cache hit needs no sign-in).
#'   \item \code{\link{s160_api_auth}} -- authenticate to the Survey160 API.
#'     Needed only to trigger a fresh export with
#'     \code{\link{s160_api_campaign_results}}.
#' }
#'
#' @section Raw data access:
#' Read a campaign's raw results:
#' \itemize{
#'   \item \code{\link{s160_gcs_campaign_results_read}} -- read a campaign
#'     export from Cloud Storage.
#'   \item \code{\link{s160_read_csv}} / \code{\link{s160_csv_header}} -- read
#'     a campaign export, or just its column names, from a local file.
#'   \item \code{\link{s160_gcs_campaign_results_list}} /
#'     \code{\link{s160_gcs_campaign_results_files}} /
#'     \code{\link{s160_gcs_campaign_results_status}} -- list campaigns, list
#'     a campaign's files, and check when its export last updated.
#'   \item \code{\link{s160_api_campaign_results}} -- trigger a fresh export
#'     and read it; \code{\link{s160_api_campaign_get}} reads a campaign's
#'     attributes.
#'   \item \code{\link{s160_config}} / \code{\link{s160_datasets}} -- the
#'     environments and datasets the package can reach.
#' }
#'
#' @section Latency analysis:
#' Turn a campaign export into a recipient-latency report
#':
#' \itemize{
#'   \item \code{\link{latency_run}} -- build the config from the export and
#'     run the report; \code{\link{latency_report}} runs it on a config you
#'     supply.
#'   \item \code{\link{latency_build_config}} /
#'     \code{\link{latency_validate_config}} /
#'     \code{\link{latency_discover_questions}} /
#'     \code{\link{latency_config_hash}} -- build, check, and fingerprint a
#'     config.
#'   \item \code{\link{latency_input_columns}} -- the columns to read, to
#'     project a large export.
#'   \item \code{\link{latency_funnel}} -- reduce a report to funnel counts.
#'   \item \code{\link{reason_columns}} -- the drop-off reason counts (delivery
#'     errors by code, terminated, opted out) the report carries.
#'   \item \code{\link{question_funnel}} / \code{\link{question_timestamps}} /
#'     \code{\link{parse_campaign_timestamps}} -- per-question views straight
#'     from the export.
#' }
#'
#' @section Disposition screening:
#' Screen a phone sample on prior contact, and measure the funnel across
#' recipients:
#' \itemize{
#'   \item \code{\link{disposition_pull}} -- download the disposition dataset
#'     (cached locally).
#'   \item \code{\link{disposition_screen}} -- append the screening columns to
#'     your sample, 1:1 with its rows.
#'   \item \code{\link{disposition_summary}} / \code{\link{disposition_records}}
#'     -- query the dataset: one row per phone, or the stored rows, one per
#'     phone and campaign.
#'   \item \code{\link{disposition_funnel}} -- funnel counts and rates by any
#'     dimension.
#'   \item \code{\link{disposition_steps}} / \code{\link{disposition_paths}} --
#'     each number's campaigns in time order: per-campaign history (what
#'     happened after k non-responses) or one path per phone with sequence
#'     patterns (no reply, then engaged, then completed).
#'   \item \code{\link{disposition_recontact}} -- per group of campaigns (a
#'     project, a client), the numbers another group had contacted before.
#'   \item \code{\link{disposition_periods}} -- one row per number and
#'     period sent (a group of campaigns, a week or a month), with the
#'     period's outcome and the history before it.
#'   \item \code{\link{completion_model_fit}} / \code{\link{completion_estimate}} /
#'     \code{\link{completion_sample_size}} / \code{\link{completion_score}}
#'     -- fit the opt-in and completion rate models from the dataset, then
#'     estimate a planned survey's rates from its sample and design, the
#'     sends a target number of completes needs, or each number's chance of
#'     completing (to rank or trim a sample).
#'   \item \code{\link{disposition_run}} / \code{\link{disposition_input_columns}}
#'     -- build the per-respondent rows from one campaign export (the producer
#'     side of the dataset).
#' }
#'
#' @section Opt-out screening:
#' Flag opted-out numbers in a phone sample:
#' \itemize{
#'   \item \code{\link{opt_out_pull}} -- download the opt-out list (cached
#'     locally).
#'   \item \code{\link{opt_out_screen}} -- append \code{opted_out} and
#'     \code{opt_out_date} to your sample, 1:1 with its rows.
#' }
#'
#' @section Campaign metrics:
#' Work with the consolidated per-campaign metrics projection -- funnel counts
#' and Project Tracker dimensions per campaign, date, and hour
#':
#' \itemize{
#'   \item \code{\link{campaign_metrics_pull}} -- download the projection
#'     (cached locally).
#'   \item \code{\link{campaign_metrics_records}} -- read it into
#'     analysis-ready cells, one row per cell.
#'   \item \code{\link{campaign_metrics_summary}} -- funnel counts and rates by
#'     any dimension.
#'   \item \code{\link{campaign_metrics_latency}} -- recipient latency by any
#'     dimension, per segment and threshold.
#'   \item \code{\link{funnel_rates}} -- the funnel-rate definitions shared with
#'     \code{\link{disposition_funnel}}.
#' }
#'
#' @section Live delivery metrics:
#' Follow delivery errors across every campaign in the live phone lists, from the
#' hour-by-hour fleet-wide counts (one file per ET day):
#' \itemize{
#'   \item \code{\link{live_metrics_pull}} -- download a range of days (a
#'     finished day is cached; recent days are re-fetched).
#'   \item \code{\link{live_metrics_records}} -- read them into one frame, one
#'     row per day, hour, carrier, brand, campaign and error code.
#'   \item \code{\link{live_metrics_error_rates}} -- daily and cumulative error
#'     rates by carrier (or any dimension), with codes such as 4780 split out.
#' }
#'
#' @section Utilities:
#' \itemize{
#'   \item \code{\link{utils_fix_double_utf8}} -- detect or repair
#'     double-encoded text (mojibake) in an export.
#' }
#'
#' @section Local cache:
#' \code{\link{disposition_pull}}, \code{\link{opt_out_pull}} and
#' \code{\link{campaign_metrics_pull}} download once into
#' \code{tools::R_user_dir("survey160r", "cache")} and return the cached path on
#' later calls, saying how old the copy is (\dQuote{Using cached disposition
#' projection (3 days old): ...}). A cache hit needs no sign-in and never checks
#' Cloud Storage, so pass \code{refresh = TRUE} for today's data, or
#' \code{dest =} to keep a copy elsewhere. \code{\link{live_metrics_pull}} caches
#' a day only once it is final and fetches recent days again on every pull.
#' Remove the directory to start clean.
#'
#' @section Errors and messages:
#' Every error the package raises says which function failed, what it
#' received, and what to do:
#' \preformatted{
#' s160_api_campaign_results: `timeout` must be a positive number, not -1.
#' s160_gcs_campaign_results_read: file not found: gs://.../744_raw_data_download.csv.
#'   List the campaign's files with s160_gcs_campaign_results_files(744, env = "prod"), ...
#' }
#' Progress (downloads, export polling, cache hits) goes to \code{message()},
#' so \code{suppressMessages()} silences it and a log captures it.
#'
#' Errors are classed, so a script can catch exactly what it expects with
#' \code{tryCatch()} instead of matching message text:
#' \itemize{
#'   \item \code{s160_error} -- every error raised by survey160r itself (never
#'     one from R or a dependency).
#'   \item \code{s160_not_initialized} -- \code{\link{s160_gcs_init}} /
#'     \code{\link{s160_api_auth}} has not run in this session.
#'   \item \code{s160_not_found} -- a campaign, export file, local file or
#'     dataset does not exist.
#'   \item \code{s160_http_error} -- the Survey160 API answered a request with
#'     an error; \code{s160_auth_error} -- the sign-in itself was refused. Both
#'     carry the HTTP status code in the condition's \code{status} field.
#'   \item \code{s160_config_error} -- a latency config (or the export it is
#'     checked against) fails \code{\link{latency_validate_config}}.
#' }
#' \preformatted{
#' tryCatch(
#'   s160_gcs_campaign_results_read(744),
#'   s160_not_initialized = function(e) { s160_gcs_init(); s160_gcs_campaign_results_read(744) },
#'   s160_not_found = function(e) NULL
#' )
#' }
#'
#' Persisting results, walking the whole campaign fleet, and scheduling live
#' in consumer projects; this package returns in-memory data frames, except
#' \code{\link{disposition_steps}}, \code{\link{disposition_paths}},
#' \code{\link{disposition_recontact}} and \code{\link{disposition_periods}},
#' which return lazy \pkg{dbplyr} tables that DuckDB computes on
#' \code{collect()}.
"_PACKAGE"
