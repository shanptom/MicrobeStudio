# ============================================================
# USAGE TELEMETRY FOR MICROBESTUDIO
# ============================================================
# OFF unless the server operator sets MICROBESTUDIO_TELEMETRY=1. When on:
#
# Before consent: one number per day (how many times the app was opened).
# After the user clicks "I Agree": a random session ID, start/end time,
# country (derived from the browser's timezone), browser and OS family,
# tabs viewed and tools run.
#
# Never read or stored: IP address, city/region, raw user agent, input
# values, uploaded data, error messages, the Shiny session token.
# This file makes no network requests.
#
# Storage: MICROBESTUDIO_TELEMETRY_DB (default data/telemetry.sqlite). On a
# server, point it outside the release folder so deploys keep it. Never commit it.
# ============================================================

telemetry_enabled <- function() {
  tolower(Sys.getenv("MICROBESTUDIO_TELEMETRY", "")) %in% c("1", "true", "yes")
}

telemetry_db_path <- function() {
  Sys.getenv("MICROBESTUDIO_TELEMETRY_DB", "data/telemetry.sqlite")
}

# Open a connection, run fn(con), always close. Telemetry must never break the
# app, so failures become warnings. Returns TRUE on success.
with_telemetry_db <- function(path, fn) {
  tryCatch({
    con <- DBI::dbConnect(RSQLite::SQLite(), path)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    DBI::dbExecute(con, "PRAGMA busy_timeout=2000;")
    DBI::dbExecute(con, "PRAGMA foreign_keys=ON;")
    fn(con)
    TRUE
  }, error = function(e) {
    warning("Telemetry unavailable: ", conditionMessage(e), call. = FALSE)
    FALSE
  })
}

# Returns NULL when telemetry is off or its storage is unusable.
initialize_telemetry <- function(path = telemetry_db_path()) {
  if (!telemetry_enabled()) return(NULL)
  if (!dir.exists(dirname(path))) {
    warning("Telemetry disabled: no directory ", dirname(path), call. = FALSE)
    return(NULL)
  }
  ok <- with_telemetry_db(path, function(con) {
    # Not WAL: the nightly report reads as another user with read-only access.
    DBI::dbGetQuery(con, "PRAGMA journal_mode=DELETE;")
    for (sql in c(
      "CREATE TABLE IF NOT EXISTS daily_visits (
         day TEXT PRIMARY KEY, visits INTEGER NOT NULL)",
      "CREATE TABLE IF NOT EXISTS user_sessions (
         session_id TEXT PRIMARY KEY, session_start TEXT NOT NULL,
         session_end TEXT, session_duration_seconds INTEGER,
         country TEXT NOT NULL, browser TEXT NOT NULL, os TEXT NOT NULL)",
      "CREATE TABLE IF NOT EXISTS page_views (
         id INTEGER PRIMARY KEY, timestamp TEXT NOT NULL, tab_name TEXT NOT NULL,
         session_id TEXT NOT NULL REFERENCES user_sessions(session_id))",
      "CREATE TABLE IF NOT EXISTS tool_usage (
         id INTEGER PRIMARY KEY, timestamp TEXT NOT NULL, tool_name TEXT NOT NULL,
         session_id TEXT NOT NULL REFERENCES user_sessions(session_id))"
    )) DBI::dbExecute(con, sql)
  })
  if (!ok) return(NULL)
  Sys.chmod(path, "0640", use_umask = FALSE)
  list(path = path)
}

# ------------------------------------------------------------
# Coarse client details (sent by the browser only on consent)
# ------------------------------------------------------------

# Browser-supplied values are untrusted: accept only expected strings.
one_of <- function(x, allowed) {
  if (is.character(x) && length(x) == 1 && x %in% allowed) x else "Unknown"
}

# Map an IANA timezone to a country name using the system tz database.
load_timezone_countries <- function(dir = "/usr/share/zoneinfo") {
  tryCatch({
    read_tab <- function(f) {
      lines <- readLines(file.path(dir, f), encoding = "UTF-8", warn = FALSE)
      strsplit(lines[nzchar(lines) & !startsWith(lines, "#")], "\t")
    }
    iso <- read_tab("iso3166.tab")
    names_by_code <- setNames(vapply(iso, `[`, "", 2), vapply(iso, `[`, "", 1))
    names_by_code[["US"]] <- "United States" # match historical rows
    names_by_code[["GB"]] <- "United Kingdom"
    zones <- read_tab("zone.tab")
    out <- setNames(unname(names_by_code[vapply(zones, `[`, "", 1)]),
                    vapply(zones, `[`, "", 3))
    # Old names some browsers still report, e.g. Asia/Calcutta. Direct entries
    # win, because links can point at a zone in a different country.
    zi <- readLines(file.path(dir, "tzdata.zi"), warn = FALSE)
    links <- strsplit(zi[startsWith(zi, "L ")], " ")
    target <- vapply(links, `[`, "", 2)
    alias <- vapply(links, `[`, "", 3)
    add <- !(alias %in% names(out)) & target %in% names(out)
    c(out, setNames(unname(out[target[add]]), alias[add]))
  }, error = function(e) character(0))
}

timezone_countries <- load_timezone_countries()

country_from_timezone <- function(tz) {
  tz <- one_of(tz, names(timezone_countries))
  if (tz == "Unknown") tz else unname(timezone_countries[[tz]])
}

# ------------------------------------------------------------
# Logging
# ------------------------------------------------------------

# Anonymous daily total. Holds nothing about the visitor.
count_visit <- function(telemetry) {
  if (is.null(telemetry)) return(invisible())
  with_telemetry_db(telemetry$path, function(con) DBI::dbExecute(con, "
    INSERT INTO daily_visits VALUES (date('now', 'localtime'), 1)
    ON CONFLICT(day) DO UPDATE SET visits = visits + 1"))
  invisible()
}

# Call only after consent. Until then the log_* functions do nothing.
start_telemetry_session <- function(telemetry, session, client = NULL) {
  if (is.null(telemetry) || !is.null(session$userData$telemetry_id)) return(invisible())
  if (!is.list(client)) client <- list()
  id <- uuid::UUIDgenerate(use.time = FALSE) # random; not the Shiny token
  ok <- with_telemetry_db(telemetry$path, function(con) DBI::dbExecute(con, "
    INSERT INTO user_sessions (session_id, session_start, country, browser, os)
    VALUES (?, datetime('now', 'localtime'), ?, ?, ?)", params = list(
      id,
      country_from_timezone(client$timezone),
      one_of(client$browser, c("Chrome", "Edge", "Firefox", "Opera", "Safari")),
      one_of(client$os, c("Android", "iOS", "Linux", "macOS", "Windows")))))
  if (ok) {
    session$userData$telemetry_id <- id
    session$userData$telemetry_start <- Sys.time()
  }
  invisible()
}

end_telemetry_session <- function(telemetry, session) {
  id <- session$userData$telemetry_id
  if (is.null(id)) return(invisible())
  secs <- round(as.numeric(difftime(Sys.time(), session$userData$telemetry_start, units = "secs")))
  with_telemetry_db(telemetry$path, function(con) DBI::dbExecute(con, "
    UPDATE user_sessions
    SET session_end = datetime('now', 'localtime'), session_duration_seconds = ?
    WHERE session_id = ?", params = list(secs, id)))
  invisible()
}

telemetry_tabs <- c(
  "home", "upload", "filter", "rarefaction", "abundance", "alpha", "dendrogram",
  "ordination", "permanova", "metadata", "regression", "indicator", "manual"
)

log_tab_view <- function(telemetry, session, tab_name) {
  id <- session$userData$telemetry_id
  if (is.null(id) || one_of(tab_name, telemetry_tabs) == "Unknown") return(invisible())
  with_telemetry_db(telemetry$path, function(con) DBI::dbExecute(con, "
    INSERT INTO page_views (session_id, tab_name, timestamp)
    VALUES (?, ?, datetime('now', 'localtime'))", params = list(id, tab_name)))
  invisible()
}

log_tool_usage <- function(telemetry, session, tool_name) {
  id <- session$userData$telemetry_id
  if (is.null(id)) return(invisible())
  with_telemetry_db(telemetry$path, function(con) DBI::dbExecute(con, "
    INSERT INTO tool_usage (session_id, tool_name, timestamp)
    VALUES (?, ?, datetime('now', 'localtime'))", params = list(id, tool_name)))
  invisible()
}
