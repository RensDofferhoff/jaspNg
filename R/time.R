# Shared Time / Date / Calendar Stepping helpers (pure base R, zero extra dependencies).
# Mirrors `python/packages/jasp-sdk/src/jasp/time.py` and `jasp_stats.prophet` calendar stepping.

#' Conversion factors from JASP time units to seconds.
#' @export
JASP_UNIT_TO_SECONDS <- c(
  secs    = 1.0,
  seconds = 1.0,
  mins    = 60.0,
  minutes = 60.0,
  hours   = 3600.0,
  days    = 86400.0,
  weeks   = 7.0 * 86400.0
)

#' Conversion factors from JASP time units to days.
#' @export
JASP_UNIT_TO_DAYS <- c(
  secs    = 1.0 / 86400.0,
  seconds = 1.0 / 86400.0,
  mins    = 1.0 / 1440.0,
  minutes = 1.0 / 1440.0,
  hours   = 1.0 / 24.0,
  days    = 1.0,
  weeks   = 7.0,
  years   = 365.0
)

.TIME_NONFINITE_STRS <- c("Inf", "+Inf", "-Inf", "Infinity", "+Infinity", "-Infinity", "NaN", "NA")
.TIME_NUMBER_RE      <- "^[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$"
.TIME_YEAR_MONTH_RE  <- "^[0-9]{4}\\.[0-9]{1,2}$"
.TIME_SHORT_DATE_RE  <- "^([0-9]{1,2})[-/.]([0-9]{1,2})(?:[-/.]([0-9]{1,2}))?\\.?$"
.TIME_DATE_RE        <- paste0(
  "^([0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}|[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4})",
  "(?:[T ]([0-9]{2}):([0-9]{2})(?::([0-9]{2})(\\.[0-9]+)?)?(Z|[+-][0-9]{2}:?[0-9]{2})?)?$"
)

.is_leap_year <- function(year) {
  (year %% 4L == 0L) & ((year %% 100L != 0L) | (year %% 400L == 0L))
}

.days_in_month <- function(year, month) {
  mdays <- c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)
  d <- mdays[month]
  if (month == 2L && .is_leap_year(year)) 29L else d
}

.valid_gregorian_date <- function(year, month, day) {
  if (is.na(year) || is.na(month) || is.na(day)) return(FALSE)
  if (year < 1L || year > 9999L || month < 1L || month > 12L || day < 1L) return(FALSE)
  day <= .days_in_month(year, month)
}

# Pure proleptic Gregorian days-since-1970-01-01 (exact across years 0001..9999, no OS DST/mktime quirks).
.civil_to_epoch_days <- function(year, month, day) {
  y <- as.double(year) - as.double(month <= 2L)
  era <- floor(y / 400.0)
  yoe <- y - era * 400.0
  m_adj <- as.double(month) + ifelse(month > 2L, -3.0, 9.0)
  doy <- floor((153.0 * m_adj + 2.0) / 5.0) + as.double(day) - 1.0
  doe <- yoe * 365.0 + floor(yoe / 4.0) - floor(yoe / 100.0) + doy
  era * 146097.0 + doe - 719468.0
}

.epoch_days_to_civil <- function(z) {
  z2 <- floor(as.double(z)) + 719468.0
  era <- floor(z2 / 146097.0)
  doe <- z2 - era * 146097.0
  yoe <- floor((doe - floor(doe / 1460.0) + floor(doe / 36524.0) - floor(doe / 146096.0)) / 365.0)
  y <- yoe + era * 400.0
  doy <- doe - (365.0 * yoe + floor(yoe / 4.0) - floor(yoe / 100.0))
  mp <- floor((5.0 * doy + 2.0) / 153.0)
  day <- as.integer(doy - floor((153.0 * mp + 2.0) / 5.0) + 1.0)
  month <- as.integer(mp + ifelse(mp < 10.0, 3.0, -9.0))
  year <- as.integer(y + as.double(month <= 2L))
  list(year = year, month = month, day = day)
}

.TIME_LOWER_EPOCH <- .civil_to_epoch_days(1L, 1L, 1L) * 86400.0
.TIME_UPPER_EPOCH <- (.civil_to_epoch_days(9999L, 12L, 31L) + 1.0) * 86400.0

.is_short_date_str <- function(text) {
  m <- regexec(.TIME_SHORT_DATE_RE, text, perl = TRUE)
  reg <- regmatches(text, m)[[1L]]
  if (length(reg) < 3L) return(FALSE)
  a <- suppressWarnings(as.integer(reg[2L]))
  b <- suppressWarnings(as.integer(reg[3L]))
  !is.na(a) && !is.na(b) && a >= 1L && a <= 31L && b >= 1L && b <= 31L && min(a, b) <= 12L
}

.coerce_single_epoch <- function(x, arg_name = "timestamp") {
  if (inherits(x, "Date")) {
    if (length(x) != 1L || is.na(x)) {
      jasp_validation_error(sprintf("Invalid %s.", arg_name))
    }
    return(as.double(x) * 86400.0)
  }
  if (inherits(x, "POSIXt")) {
    v <- as.double(as.POSIXct(x))[1L]
    if (is.na(v) || !is.finite(v)) {
      jasp_validation_error(sprintf("Invalid %s.", arg_name))
    }
    return(v)
  }
  if (is.numeric(x)) {
    v <- as.double(x)[1L]
    if (is.na(v) || !is.finite(v)) {
      jasp_validation_error(sprintf("Invalid %s.", arg_name))
    }
    return(v)
  }
  if (is.character(x) && length(x) >= 1L) {
    parsed <- jasp_parse_time_axis(x[1L], strict_date = TRUE)
    if (!identical(parsed$status, "date") || length(parsed$t) != 1L) {
      jasp_validation_error(sprintf(
        "'%s' must be in a date-like format (e.g., yyyy-mm-dd hh:mm:ss or yyyy-mm-dd).",
        arg_name
      ))
    }
    return(parsed$t[1L])
  }
  jasp_validation_error(sprintf("Invalid %s.", arg_name))
}

#' Strictly interpret a Time axis vector (`Date`, `POSIXct`/`POSIXlt`, numeric, or string/factor).
#'
#' Supports native `Date`/`POSIXt`, numeric columns, ISO `YYYY-MM-DD[ HH:MM:SS[Z|+-HH:MM]]`,
#' and unambiguous `DMY`/`MDY` dates, while flagging ambiguous `DMY`/`MDY`, ambiguous `YYYY.MM`
#' float encodings, mixed timezones, missing values, and unsupported strings.
#'
#' Returns a named list with:
#' - `t`: numeric vector (UTC epoch seconds if `status == "date"`, numeric values if `"numeric"`,
#'   or `1..n` fallback if `"invalid"`/`"ambiguous"`),
#' - `is_date`: logical scalar (`TRUE` iff `status == "date"`),
#' - `status`: `"date"`, `"numeric"`, `"ambiguous"`, or `"invalid"`,
#' - `affected_rows`: 1-indexed integer vector of offending rows (empty on success),
#' - `reason`: `NULL`, `"missing"`, `"unsupported"`, `"yearMonth"`, or `"inconsistent"`,
#' - `date_conventions`: character vector (subset of `c("ymd", "dmy", "mdy")`).
#' @export
jasp_parse_time_axis <- function(values, strict_date = FALSE) {
  n <- length(values)
  fallback <- function(status, rows, reason = "unsupported") {
    list(
      t                = as.double(seq_len(n)),
      is_date          = FALSE,
      status           = status,
      affected_rows    = as.integer(rows),
      reason           = reason,
      date_conventions = character(0)
    )
  }

  if (is.null(values) || n == 0L) {
    return(list(
      t                = numeric(0),
      is_date          = FALSE,
      status           = "invalid",
      affected_rows    = integer(0),
      reason           = "unsupported",
      date_conventions = character(0)
    ))
  }

  # 1. Native Date
  if (inherits(values, "Date")) {
    bad <- which(is.na(values))
    if (length(bad) > 0L) return(fallback("invalid", bad, "missing"))
    return(list(
      t                = as.double(values) * 86400.0,
      is_date          = TRUE,
      status           = "date",
      affected_rows    = integer(0),
      reason           = NULL,
      date_conventions = character(0)
    ))
  }

  # 2. Native POSIXct / POSIXlt
  if (inherits(values, "POSIXt")) {
    ep <- as.double(as.POSIXct(values))
    bad <- which(is.na(ep) | !is.finite(ep))
    if (length(bad) > 0L) return(fallback("invalid", bad, "missing"))
    return(list(
      t                = ep,
      is_date          = TRUE,
      status           = "date",
      affected_rows    = integer(0),
      reason           = NULL,
      date_conventions = character(0)
    ))
  }

  # 3. Native numeric / integer
  if (is.numeric(values) || is.integer(values)) {
    if (isTRUE(strict_date)) return(fallback("invalid", seq_len(n), "unsupported"))
    nums <- as.double(values)
    bad <- which(is.na(nums) | !is.finite(nums))
    if (length(bad) > 0L) return(fallback("invalid", bad, "missing"))
    return(list(
      t                = nums,
      is_date          = FALSE,
      status           = "numeric",
      affected_rows    = integer(0),
      reason           = NULL,
      date_conventions = character(0)
    ))
  }

  if (is.logical(values)) {
    return(fallback("invalid", seq_len(n), "unsupported"))
  }

  # 4. Character / Factor strings
  raw_chr <- as.character(values)
  texts <- ifelse(is.na(raw_chr), NA_character_, trimws(raw_chr))
  bad_missing <- which(is.na(texts) | !nzchar(texts) | (texts %in% .TIME_NONFINITE_STRS))
  if (length(bad_missing) > 0L) {
    return(fallback("invalid", bad_missing, "missing"))
  }

  # Numeric string detection (when strict_date == FALSE)
  if (!isTRUE(strict_date) && all(grepl(.TIME_NUMBER_RE, texts, perl = TRUE))) {
    nums <- suppressWarnings(as.double(texts))
    bad_nf <- which(is.na(nums) | !is.finite(nums))
    if (length(bad_nf) > 0L) return(fallback("invalid", bad_nf, "missing"))

    if (all(grepl(.TIME_YEAR_MONTH_RE, texts, perl = TRUE))) {
      parts_ym <- strsplit(texts, ".", fixed = TRUE)
      years_ym <- vapply(parts_ym, function(p) as.integer(p[1L]), integer(1L))
      months_ym <- vapply(parts_ym, function(p) as.integer(p[2L]), integer(1L))
      if (all(years_ym >= 1L & months_ym >= 1L & months_ym <= 12L)) {
        ord <- order(nums, seq_len(n))
        periods <- years_ym[ord] * 12L + months_ym[ord]
        ordered_vals <- nums[ord]
        conflicts <- integer(0)
        if (n >= 2L) {
          for (j in seq_len(n - 1L)) {
            pdiff <- periods[j + 1L] - periods[j]
            vdiff <- ordered_vals[j + 1L] - ordered_vals[j]
            if (pdiff < 0L || (vdiff == 0.0 && pdiff != 0L)) {
              conflicts <- c(conflicts, ord[j], ord[j + 1L])
            }
          }
        }
        if (length(conflicts) > 0L) {
          return(fallback("ambiguous", sort(unique(conflicts)), "yearMonth"))
        }
      }
    }

    return(list(
      t                = nums,
      is_date          = FALSE,
      status           = "numeric",
      affected_rows    = integer(0),
      reason           = NULL,
      date_conventions = character(0)
    ))
  }

  # Strict date / datetime string parsing
  kinds        <- rep("invalid", n)
  years        <- integer(n)
  months       <- integer(n)
  days         <- integer(n)
  hours        <- integer(n)
  minutes      <- integer(n)
  seconds      <- numeric(n)
  offsets      <- numeric(n)
  has_zone     <- logical(n)
  dmy_ok       <- logical(n)
  mdy_ok       <- logical(n)
  local_first  <- integer(n)
  local_second <- integer(n)

  for (idx in seq_len(n)) {
    t_str <- texts[idx]
    m <- regexec(.TIME_DATE_RE, t_str, perl = TRUE)
    reg <- regmatches(t_str, m)[[1L]]
    if (length(reg) == 0L) {
      if (.is_short_date_str(t_str)) kinds[idx] <- "ambiguous"
      next
    }
    date_txt <- reg[2L]
    seps <- gsub("[0-9]", "", date_txt, perl = TRUE)
    if (nchar(seps) != 2L || substr(seps, 1L, 1L) != substr(seps, 2L, 2L)) next
    parts <- strsplit(date_txt, "[-/.]", perl = TRUE)[[1L]]

    hr <- if (length(reg) >= 3L && nzchar(reg[3L])) as.integer(reg[3L]) else 0L
    mn <- if (length(reg) >= 4L && nzchar(reg[4L])) as.integer(reg[4L]) else 0L
    sec_whole <- if (length(reg) >= 5L && nzchar(reg[5L])) reg[5L] else ""
    sec_frac  <- if (length(reg) >= 6L && nzchar(reg[6L])) reg[6L] else ""
    sec <- if (nzchar(sec_whole)) suppressWarnings(as.double(paste0(sec_whole, sec_frac))) else 0.0
    if (is.na(hr) || is.na(mn) || hr > 23L || mn > 59L || is.na(sec) || !is.finite(sec) || sec >= 60.0) {
      next
    }

    zone <- if (length(reg) >= 7L) reg[7L] else ""
    off_s <- 0.0
    if (nzchar(zone)) {
      has_zone[idx] <- TRUE
      if (!identical(zone, "Z")) {
        z_clean <- gsub(":", "", zone, fixed = TRUE)
        zh <- suppressWarnings(as.integer(substr(z_clean, 2L, 3L)))
        zm <- suppressWarnings(as.integer(substr(z_clean, 4L, 5L)))
        if (is.na(zh) || is.na(zm) || zh > 23L || zm > 59L) next
        sgn <- if (substr(z_clean, 1L, 1L) == "-") -1.0 else 1.0
        off_s <- (zh * 3600.0 + zm * 60.0) * sgn
      }
    }

    hours[idx]   <- hr
    minutes[idx] <- mn
    seconds[idx] <- sec
    offsets[idx] <- off_s

    if (nchar(parts[1L]) == 4L) {
      yr <- as.integer(parts[1L])
      mo <- as.integer(parts[2L])
      dy <- as.integer(parts[3L])
      if (.valid_gregorian_date(yr, mo, dy)) {
        years[idx]  <- yr
        months[idx] <- mo
        days[idx]   <- dy
        kinds[idx]  <- "ymd"
      }
    } else {
      yr <- as.integer(parts[3L])
      p1 <- as.integer(parts[1L])
      p2 <- as.integer(parts[2L])
      years[idx]        <- yr
      local_first[idx]  <- p1
      local_second[idx] <- p2
      dmy_ok[idx]       <- .valid_gregorian_date(yr, p2, p1)
      mdy_ok[idx]       <- .valid_gregorian_date(yr, p1, p2)
      if (dmy_ok[idx] || mdy_ok[idx]) kinds[idx] <- "local"
    }
  }

  inconsistent <- integer(0)
  local_indices <- which(kinds == "local")
  all_dmy <- FALSE
  if (length(local_indices) > 0L) {
    all_dmy <- all(dmy_ok[local_indices])
    all_mdy <- all(mdy_ok[local_indices])
    if (xor(all_dmy, all_mdy)) {
      if (all_dmy) {
        days[local_indices]   <- local_first[local_indices]
        months[local_indices] <- local_second[local_indices]
      } else {
        months[local_indices] <- local_first[local_indices]
        days[local_indices]   <- local_second[local_indices]
      }
    } else {
      kinds[local_indices] <- if (all_dmy && all_mdy) "ambiguous" else "invalid"
      if (!all_dmy && !all_mdy) inconsistent <- local_indices
    }
  }

  date_rows <- which(kinds %in% c("ymd", "local"))
  if (length(date_rows) > 0L && any(has_zone[date_rows]) && !all(has_zone[date_rows])) {
    kinds[date_rows] <- "ambiguous"
  }

  if (length(inconsistent) > 0L) return(fallback("invalid", inconsistent, "inconsistent"))
  if (any(kinds == "invalid"))   return(fallback("invalid", which(kinds == "invalid"), "unsupported"))
  if (any(kinds == "ambiguous")) return(fallback("ambiguous", which(kinds == "ambiguous"), "unsupported"))

  epochs_out <- .civil_to_epoch_days(years, months, days) * 86400.0 +
    hours * 3600.0 + minutes * 60.0 + seconds - offsets
  bad_range <- which(!is.finite(epochs_out) | epochs_out < .TIME_LOWER_EPOCH | epochs_out >= .TIME_UPPER_EPOCH)
  if (length(bad_range) > 0L) return(fallback("invalid", bad_range, "unsupported"))

  conventions <- character(0)
  if (any(kinds == "ymd")) conventions <- c(conventions, "ymd")
  if (length(local_indices) > 0L) conventions <- c(conventions, if (all_dmy) "dmy" else "mdy")

  list(
    t                = epochs_out,
    is_date          = TRUE,
    status           = "date",
    affected_rows    = integer(0),
    reason           = NULL,
    date_conventions = conventions
  )
}

.format_single_epoch_utc <- function(sec, fmt = "iso", date_only = FALSE) {
  if (is.na(sec) || !is.finite(sec)) return(NA_character_)
  days <- floor(sec / 86400.0)
  rem <- sec - days * 86400.0
  # Snap microsecond rounding near next day
  if (rem >= 86400.0 - 5e-7) {
    days <- days + 1.0
    rem <- 0.0
  } else if (rem < 0.0) {
    rem <- 0.0
  }
  civ <- .epoch_days_to_civil(days)
  if (identical(fmt, "display") && isTRUE(date_only)) {
    return(sprintf("%04d-%02d-%02d", civ$year, civ$month, civ$day))
  }
  hr <- as.integer(floor(rem / 3600.0))
  rem <- rem - hr * 3600.0
  mn <- as.integer(floor(rem / 60.0))
  rem <- rem - mn * 60.0
  sc <- as.integer(floor(rem))
  us <- as.integer(round((rem - sc) * 1e6))
  if (us >= 1000000L) {
    us <- 0L
    sc <- sc + 1L
    if (sc >= 60L) {
      sc <- 0L; mn <- mn + 1L
      if (mn >= 60L) {
        mn <- 0L; hr <- hr + 1L
        if (hr >= 24L) {
          hr <- 0L
          civ <- .epoch_days_to_civil(days + 1.0)
        }
      }
    }
  }
  if (identical(fmt, "display")) {
    return(sprintf("%04d-%02d-%02d %02d:%02d:%02d", civ$year, civ$month, civ$day, hr, mn, sc))
  }
  if (us > 0L) {
    frac <- sub("0+$", "", sprintf("%06d", us))
    return(sprintf("%04d-%02d-%02dT%02d:%02d:%02d.%sZ", civ$year, civ$month, civ$day, hr, mn, sc, frac))
  }
  sprintf("%04d-%02d-%02dT%02d:%02d:%02dZ", civ$year, civ$month, civ$day, hr, mn, sc)
}

#' Format UTC epoch seconds, `Date`, `POSIXt`, or numeric values for Vega-Lite temporal axes
#' (`format = "iso"`, RFC 3339 UTC) or human-readable tables (`format = "display"`).
#' When `is_date = FALSE`, returns numeric values unchanged. Supports scalars and vectors.
#' @export
jasp_format_time_value <- function(x, is_date = TRUE, format = c("iso", "display")) {
  format <- match.arg(format)
  if (!isTRUE(is_date)) {
    return(as.double(x))
  }
  if (is.null(x) || length(x) == 0L) return(character(0))
  if (is.character(x)) return(x)
  if (inherits(x, "Date")) {
    if (identical(format, "display")) {
      return(ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d")))
    }
    ep <- as.double(x) * 86400.0
    return(vapply(ep, .format_single_epoch_utc, character(1L), fmt = "iso", date_only = FALSE))
  }
  ep <- if (inherits(x, "POSIXt")) as.double(as.POSIXct(x)) else as.double(x)
  if (identical(format, "display")) {
    fin <- ep[is.finite(ep)]
    all_mid <- length(fin) > 0L && all(abs(fin - round(fin / 86400.0) * 86400.0) < 1e-6)
    return(vapply(ep, .format_single_epoch_utc, character(1L), fmt = "display", date_only = all_mid))
  }
  vapply(ep, .format_single_epoch_utc, character(1L), fmt = "iso", date_only = FALSE)
}

#' Generate `n_periods` future UTC epoch seconds after `start_epoch` with calendar-exact
#' month/year stepping (clamping month-end / leap days) matching Python `jasp.make_period_steps()`.
#' @export
jasp_make_period_steps <- function(start_epoch, n_periods, unit, include_start = FALSE) {
  start_ep <- .coerce_single_epoch(start_epoch, "start_epoch")
  n_p <- suppressWarnings(as.integer(n_periods)[1L])
  if (is.na(n_p) || n_p < 0L) {
    jasp_validation_error("Number of periods must be a non-negative integer.")
  }
  unit_s <- tolower(trimws(as.character(unit)[1L]))
  if (n_p == 0L) {
    return(if (isTRUE(include_start)) start_ep else numeric(0))
  }

  if (unit_s %in% c("months", "years")) {
    base_days <- floor(start_ep / 86400.0)
    rem_sec <- start_ep - base_days * 86400.0
    civ <- .epoch_days_to_civil(base_days)
    ks <- seq_len(n_p)
    steps <- numeric(n_p)
    if (identical(unit_s, "months")) {
      for (i in ks) {
        tot_m <- (civ$year * 12L + (civ$month - 1L)) + i
        new_y <- as.integer(floor(tot_m / 12.0))
        new_m <- as.integer(tot_m - new_y * 12L) + 1L
        new_d <- min(civ$day, .days_in_month(new_y, new_m))
        steps[i] <- .civil_to_epoch_days(new_y, new_m, new_d) * 86400.0 + rem_sec
      }
    } else {
      for (i in ks) {
        new_y <- civ$year + i
        new_d <- min(civ$day, .days_in_month(new_y, civ$month))
        steps[i] <- .civil_to_epoch_days(new_y, civ$month, new_d) * 86400.0 + rem_sec
      }
    }
  } else if (unit_s %in% names(JASP_UNIT_TO_SECONDS)) {
    step_sec <- unname(JASP_UNIT_TO_SECONDS[[unit_s]])
    steps <- start_ep + as.double(seq_len(n_p)) * step_sec
  } else {
    jasp_validation_error(sprintf("Unsupported periodical prediction unit '%s'.", unit_s))
  }

  if (isTRUE(include_start)) c(start_ep, steps) else steps
}

#' Generate UTC epoch timestamps from `start_epoch` to `end_epoch` (inclusive) stepping by `unit`,
#' with calendar-exact `"months"` / `"years"` stepping and DoS step-count guards.
#' @export
jasp_make_range_sequence <- function(start_epoch, end_epoch, unit, max_steps = 200000L) {
  start_ep <- .coerce_single_epoch(start_epoch, "start_epoch")
  end_ep   <- .coerce_single_epoch(end_epoch, "end_epoch")
  if (end_ep < start_ep) {
    jasp_validation_error("'End' must be on or after 'Start'.")
  }
  unit_s <- tolower(trimws(as.character(unit)[1L]))
  cap <- as.integer(max_steps)[1L]

  if (identical(unit_s, "months")) {
    s_civ <- .epoch_days_to_civil(floor(start_ep / 86400.0))
    e_civ <- .epoch_days_to_civil(floor(end_ep / 86400.0))
    est <- max(0L, (e_civ$year - s_civ$year) * 12L + (e_civ$month - s_civ$month) + 1L)
    if (est > min(cap, 50000L)) {
      jasp_validation_error(sprintf(
        "Prediction date range exceeds maximum of %d steps.", min(cap, 50000L)
      ))
    }
    cand <- jasp_make_period_steps(start_ep, est, "months", include_start = TRUE)
    return(cand[cand <= end_ep + 1e-6])
  }

  if (identical(unit_s, "years")) {
    s_civ <- .epoch_days_to_civil(floor(start_ep / 86400.0))
    e_civ <- .epoch_days_to_civil(floor(end_ep / 86400.0))
    est <- max(0L, (e_civ$year - s_civ$year) + 1L)
    if (est > min(cap, 50000L)) {
      jasp_validation_error(sprintf(
        "Prediction date range exceeds maximum of %d steps.", min(cap, 50000L)
      ))
    }
    cand <- jasp_make_period_steps(start_ep, est, "years", include_start = TRUE)
    return(cand[cand <= end_ep + 1e-6])
  }

  if (unit_s %in% names(JASP_UNIT_TO_SECONDS)) {
    step_sec <- unname(JASP_UNIT_TO_SECONDS[[unit_s]])
    n_steps <- as.integer(floor((end_ep - start_ep + 1e-6) / step_sec)) + 1L
    if (is.na(n_steps) || n_steps > cap) {
      jasp_validation_error(sprintf(
        "Prediction sequence too long (%s points); choose a coarser unit or shorter range.",
        as.character(n_steps)
      ))
    }
    return(start_ep + as.double(seq.int(0L, n_steps - 1L)) * step_sec)
  }

  jasp_validation_error(sprintf("Unsupported time unit '%s'.", unit_s))
}

#' Infer the median positive sampling interval (in seconds) from a vector of UTC epoch
#' timestamps, `Date`s, or `POSIXt` values. Falls back to `default` when fewer than two
#' distinct timestamps are present.
#' @export
jasp_infer_period_seconds <- function(epochs, default = 86400.0) {
  if (is.null(epochs) || length(epochs) < 2L) return(as.double(default))
  ep <- if (inherits(epochs, "Date")) {
    as.double(epochs) * 86400.0
  } else if (inherits(epochs, "POSIXt")) {
    as.double(as.POSIXct(epochs))
  } else {
    as.double(epochs)
  }
  fin <- ep[is.finite(ep)]
  if (length(fin) < 2L) return(as.double(default))
  u <- sort(unique(fin))
  if (length(u) < 2L) return(as.double(default))
  diffs <- diff(u)
  diffs <- diffs[is.finite(diffs) & diffs > 0.0]
  if (length(diffs) == 0L) return(as.double(default))
  as.double(stats::median(diffs))
}
