# hsical — hyperspectral scan calibration & logging companion
# 2.1 (2026-07-14): one scan, one panel. A scan is five numbers — lines, samples,
# start, stop, fov — and everything else (length, xres, yres, aspect ratio, ideal
# FOV) is derived from them. "Test", "confirmation" and "target" were never
# different objects, only different things to look at, so v2.0's split cards and
# duplicated .hdr pickers are gone. hsical owns no schema: the form is an argument
# collector for HSItools::hsi_create_metadata(). All calls ::-qualified, native
# pipe, \(x) lambdas.

# ==========================================================================
# Helpers
# ==========================================================================

`%||%` <- function(x, y) if (is.null(x)) y else x

# Label with an info tooltip
tip <- function(label, text) {
  shiny::tagList(
    label,
    bslib::tooltip(
      bsicons::bs_icon(
        "info-circle",
        size = "0.85em",
        class = "text-muted ms-1"
      ),
      text,
      placement = "right"
    )
  )
}

# Parse ENVI .hdr file. Scalars via xnum/xval; wavelength + fwhm vectors via xvec.
parse_hdr <- function(hdr_path) {
  if (!file.exists(hdr_path)) {
    return(NULL)
  }

  content <- readLines(hdr_path, warn = FALSE) |> paste(collapse = "\n")

  xval <- function(pattern) {
    m <- regmatches(content, regexpr(pattern, content, perl = TRUE))
    if (length(m) == 0 || identical(m, character(0)) || m == "") {
      NA_character_
    } else {
      m
    }
  }

  xnum <- function(key) {
    v <- xval(paste0("(?<=", key, " = )[0-9.]+"))
    if (is.na(v)) NA_real_ else as.numeric(v)
  }

  # Numeric vector from a brace-delimited block; NULL if absent. Case-insensitive
  # key, tolerant of spacing around `=`/`{`; block may span many lines with comma-
  # and/or newline-separated values. Capture group (no lookbehind) — a `(?i)` flag
  # in front of a PCRE lookbehind silently fails to match in R.
  xvec <- function(key) {
    m <- regmatches(
      content,
      regexec(
        paste0("(?i)", key, "\\s*=\\s*\\{([^}]*)\\}"),
        content,
        perl = TRUE
      )
    )[[1]]
    if (length(m) < 2) {
      return(NULL)
    }
    v <- strsplit(m[[2]], "[,\\s]+", perl = TRUE)[[1]]
    v <- suppressWarnings(as.numeric(v[nzchar(v)]))
    v[!is.na(v)]
  }

  # binning = {spectral, spatial}
  bin_m <- regmatches(
    content,
    regexpr("(?<=binning = \\{)[0-9]+, [0-9]+(?=\\})", content, perl = TRUE)
  )
  if (length(bin_m) > 0 && bin_m != "") {
    b <- as.numeric(strsplit(bin_m, ", ")[[1]])
    spec_bin <- b[1]
    spat_bin <- b[2]
  } else {
    spec_bin <- NA_real_
    spat_bin <- NA_real_
  }

  # Camera from sensor type line
  sensor_raw <- xval("(?<=sensor type = )[^\n]+")
  camera <- if (!is.na(sensor_raw)) {
    if (grepl("SWIR", sensor_raw, ignore.case = TRUE)) "SWIR" else "VNIR"
  } else {
    NA_character_
  }

  # Calibration pack: file name only. The directory is a fact about one rig's
  # disk — the two cameras' packs do not even share a folder, one living under
  # Documents and the other under Program Files — so the path would put a
  # machine's layout into the scan record. The file name is what identifies the
  # calibration, and it is what the sidecar stores.
  cal_raw <- xval("(?<=calibration pack = )[^\n]+")
  cal <- if (is.na(cal_raw)) NA_character_ else basename(trimws(cal_raw))

  # The pack file name carries the objective, but not at a fixed position: the
  # VNIR packs run it into the word (560025_20211124_OLE18.5calpack.scp) while
  # the SWIR ones set it off with underscores and precede "calpack" with one
  # (472194_OLES30_20250422_calpack_BPR.scp). Looking for the known names is
  # therefore sounder than looking at a position; longest match wins so a short
  # name nested in a longer one cannot win. The lens is unrecorded anywhere else
  # in the header, and leaving the operator to remember it is how a VNIR scan
  # ends up logged with a SWIR objective.
  lens <- if (is.na(cal)) {
    NA_character_
  } else {
    hits <- LENS_KNOWN[
      purrr::map_lgl(LENS_KNOWN, \(i) grepl(i, cal, fixed = TRUE))
    ]
    if (length(hits) == 0) NA_character_ else hits[[which.max(nchar(hits))]]
  }

  list(
    lines = xnum("lines"),
    samples = xnum("samples"),
    bands = xnum("bands"),
    fps = xnum("fps"),
    tint = xnum("tint"),
    spectral_binning = spec_bin,
    spatial_binning = spat_bin,
    camera = camera,
    calibration_pack = cal,
    lens = lens,
    acquisition_date = xval(
      "(?<=acquisition date = DATE\\(yyyy-mm-dd\\): )[0-9-]+"
    ),
    start_time = xval("(?<=Start Time = UTC TIME: )[0-9:]+"),
    stop_time = xval("(?<=Stop Time = UTC TIME: )[0-9:]+"),
    wavelengths = xvec("Wavelength"),
    fwhm = xvec("fwhm")
  )
}

# Parse Lumo .log file
parse_log <- function(log_path) {
  none <- data.frame(frame = numeric(0), count = numeric(0))
  if (!file.exists(log_path)) {
    return(list(dropped = NA_real_, recorded = NA_real_, incidents = none))
  }

  content <- readLines(log_path, warn = FALSE) |> paste(collapse = "\n")

  dropped <- regmatches(
    content,
    regexpr("(?<=incidents, )[0-9]+(?= dropped frames)", content, perl = TRUE)
  )
  recorded <- regmatches(
    content,
    regexpr("[0-9]+(?= frames recorded)", content, perl = TRUE)
  )

  # One line per incident after the summary, "<frame> <count>": where in the
  # scan each gap opened and how many frames it swallowed. The frame is the
  # recorded line the gap follows, which is what a depth correction needs.
  rows <- regmatches(
    content,
    gregexpr("(?m)^[ \t]*[0-9]+[ \t]+[0-9]+[ \t]*$", content, perl = TRUE)
  )[[1]]
  incidents <- if (length(rows) == 0) {
    none
  } else {
    parts <- strsplit(trimws(rows), "[ \t]+")
    data.frame(
      frame = purrr::map_dbl(parts, \(p) as.numeric(p[[1]])),
      count = purrr::map_dbl(parts, \(p) as.numeric(p[[2]]))
    )
  }

  list(
    dropped = if (length(dropped) == 0) NA_real_ else as.numeric(dropped),
    recorded = if (length(recorded) == 0) NA_real_ else as.numeric(recorded),
    incidents = incidents[order(incidents$frame), , drop = FALSE]
  )
}

# Did the stage keep moving while frames were dropped? The raster holds only the
# recorded lines, so if it did, the scan covers recorded + dropped steps of
# travel and the pixel size is length / (recorded + dropped); if it waited, the
# recorded count is right. The capture's own clock tells the two apart: Start
# and Stop Time either span the lost frames or they do not.
#
# Measured on 474 archive captures (2026-09-15): clean captures' duration sits
# within ±0.8 s of recorded / fps (5–95 %); every VNIR drop case matched
# (recorded + dropped) / fps within ±1 s; SWIR on Lumo v2025-96 matched
# recorded / fps only — either the stage waits or that clock is computed from
# the frames, so that case is reported, not corrected. A gap shorter than twice
# the tolerance cannot be told apart from clock scatter.
#
# Returns NULL when nothing was dropped, else list(verdict, drop_s), verdict one
# of "moved", "clock_excludes", "too_short", "no_times".
clock_gap <- function(hdr, lg) {
  if (is.null(lg) || is.na(lg[["dropped"]]) || lg[["dropped"]] == 0) {
    return(NULL)
  }

  fps <- hdr[["fps"]]
  recorded <- lg[["recorded"]]
  dropped <- lg[["dropped"]]
  secs <- \(t) {
    p <- as.numeric(strsplit(t, ":", fixed = TRUE)[[1]])
    if (length(p) != 3 || anyNA(p)) NA_real_ else sum(p * c(3600, 60, 1))
  }
  start <- if (is.na(hdr[["start_time"]])) {
    NA_real_
  } else {
    secs(hdr[["start_time"]])
  }
  stop <- if (is.na(hdr[["stop_time"]])) NA_real_ else secs(hdr[["stop_time"]])

  if (is.na(fps) || fps <= 0) {
    return(list(verdict = "no_times", drop_s = NA_real_))
  }

  # Checked before the clock is needed: a gap this short changes the pixel size
  # by a fraction of a percent whatever the clock says, and older Lumo headers
  # (2022) carry no Start/Stop Time at all.
  drop_s <- dropped / fps
  if (drop_s < 2 * CLOCK_TOLERANCE_S) {
    return(list(verdict = "too_short", drop_s = drop_s))
  }

  if (anyNA(c(recorded, start, stop))) {
    return(list(verdict = "no_times", drop_s = drop_s))
  }

  # A scan that runs past midnight UTC wraps the clock.
  duration <- (stop - start) %% 86400

  verdict <- if (
    abs(duration - (recorded + dropped) / fps) <= CLOCK_TOLERANCE_S
  ) {
    "moved"
  } else if (abs(duration - recorded / fps) <= CLOCK_TOLERANCE_S) {
    "clock_excludes"
  } else {
    "no_times"
  }

  list(verdict = verdict, drop_s = drop_s)
}

# First file in `dir` matching `pattern`, or NULL. Case-insensitive.
find_one <- function(dir, pattern) {
  hits <- list.files(
    dir,
    pattern = pattern,
    full.names = TRUE,
    ignore.case = TRUE
  )
  if (length(hits) == 0) NULL else hits[[1]]
}

# A Lumo capture folder holds the whole scan: the capture .hdr plus its WHITEREF
# and DARKREF siblings, with the .log beside them or one level up in the scan
# root. One pick gives us all four. Vendor naming is deliberate — instrument
# specificity belongs in hsical, not in HSItools.
discover_capture <- function(hdr_path) {
  capture_dir <- dirname(hdr_path)
  scan_root <- dirname(capture_dir)

  # The log is matched by the capture's own name, beside it or one level up. A
  # bare ".log$" search returns the alphabetically first hit, and a Lumo capture
  # folder holds three logs — the DARKREF one sorts ahead of the scan, so the
  # dropped-frame count logged would be the dark reference's. Finding nothing is
  # the better failure: the field stays empty instead of quietly wrong.
  log_name <- paste0(tools::file_path_sans_ext(basename(hdr_path)), ".log")

  log_path <- purrr::detect(
    file.path(c(capture_dir, scan_root), log_name),
    file.exists
  )

  list(
    target = hdr_path,
    white = find_one(capture_dir, "^WHITEREF.*\\.hdr$"),
    dark = find_one(capture_dir, "^DARKREF.*\\.hdr$"),
    log = log_path,
    scan_root = scan_root
  )
}

# The white-reference session a capture was calibrated against, nested first and
# sibling second — the order the processing runbook's inventory uses, so the lab
# has one answer to "which WR goes with this core".
#
# Nested is lab practice from 2026: the WR session is copied into
# <capture>/whiteref/, either flat (whiteref/capture/, as on 2026-09-19) or under
# its own folder (whiteref/<WR>/capture/, as on 2026-07-18). A reference-only WR
# session holds nothing but its WHITEREF_/DARKREF_ files, so the session's name
# is read off the WHITEREF_ file rather than off any folder. More than one
# distinct name is reported as ambiguous instead of quietly taking the first.
#
# Sibling is the older layout (GKUT25_01_WR_<stamp> beside GKUT25_01_<stamp>),
# kept so archive data still reads. Returns list(names, rule), rule being
# "nested", "ambiguous", "sibling" or NULL when nothing is found.
find_wr_session <- function(scan_root) {
  nested <- list.files(
    file.path(scan_root, "whiteref"),
    pattern = "^WHITEREF_.*\\.hdr$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  nested <- nested[tolower(basename(dirname(nested))) == "capture"]
  names <- nested |>
    basename() |>
    tools::file_path_sans_ext() |>
    sub(pattern = "^WHITEREF_", replacement = "", ignore.case = TRUE) |>
    unique()

  if (length(names) == 1) {
    return(list(names = names, rule = "nested", white_hdr = nested[[1]]))
  }
  if (length(names) > 1) {
    return(list(names = names, rule = "ambiguous"))
  }

  siblings <- basename(list.dirs(dirname(scan_root), recursive = FALSE))
  siblings <- siblings[wr_session_name(siblings)]

  if (length(siblings) == 0) {
    return(list(names = NULL, rule = NULL))
  }
  # The sibling session's own white reference, for its integration time.
  white <- list.files(
    file.path(dirname(scan_root), siblings[[1]], "capture"),
    pattern = "^WHITEREF_.*\\.hdr$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  list(
    names = siblings[[1]],
    rule = "sibling",
    white_hdr = if (length(white) == 0) NULL else white[[1]]
  )
}

# Marks the capture that differs from the rest of its session. A session is one
# sensor on one acquisition date; white-reference sessions are left out, since
# their exposure is meant to differ. Only settings that should hold for a whole
# session are compared — the white-reference exposure, binning and calibration
# pack. The specimen's own integration time legitimately changes from core to
# core, so it is shown in the table but never flagged.
#
# "Differs" means differs from the session's most common value, with no
# threshold: a 30 ms white reference among 3 ms ones and a 3.5 ms one are both
# worth a look, and it is information, not a verdict. A session needs three
# captures and a strict majority, or there is nothing to be odd against.
#
# Adds `odd`, a character vector of findings (empty when the capture agrees).
flag_odd <- function(records) {
  fields <- list(
    `WR ET` = \(r) {
      v <- r[["wr_et"]]
      if (is.na(v)) NA_character_ else paste(round(v, 2), "ms")
    },
    binning = \(r) {
      s <- r[["hdr"]][["spectral_binning"]]
      p <- r[["hdr"]][["spatial_binning"]]
      if (is.na(s) || is.na(p)) NA_character_ else paste0(s, "/", p)
    },
    `calibration pack` = \(r) r[["hdr"]][["calibration_pack"]]
  )

  session <- purrr::map_chr(records, \(r) {
    if (r[["is_wr"]]) {
      return(NA_character_)
    }
    paste(r[["hdr"]][["camera"]], r[["hdr"]][["acquisition_date"]])
  })

  # One row per finding: which record, and what to say about it.
  findings <- unique(stats::na.omit(session)) |>
    purrr::map(\(key) {
      members <- which(session == key)
      if (length(members) < 3) {
        return(NULL)
      }
      purrr::imap(fields, \(get, label) {
        values <- purrr::map_chr(records[members], get)
        counts <- sort(table(values[!is.na(values)]), decreasing = TRUE)
        if (length(counts) < 2 || counts[[1]] == counts[[2]]) {
          return(NULL)
        }
        usual <- names(counts)[[1]]
        off <- members[!is.na(values) & values != usual]
        data.frame(
          i = off,
          text = sprintf(
            "%s %s — others %s (%d captures)",
            label,
            values[match(off, members)],
            usual,
            counts[[1]]
          )
        )
      }) |>
        purrr::list_rbind()
    }) |>
    purrr::list_rbind()

  purrr::imap(records, \(r, i) {
    c(
      r,
      list(
        odd = if (nrow(findings) == 0) {
          character(0)
        } else {
          findings$text[findings$i == i]
        }
      )
    )
  })
}

# Every capture under a folder, with what has and has not been logged for each.
# Header text and file existence only — no capture is ever opened — so a
# campaign of fifty scans costs fifty small text reads and the panel stays
# usable on the scanning machine while a scan is running.
scan_inventory <- function(root) {
  hdrs <- list.files(
    root,
    pattern = "\\.hdr$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )

  # A capture is a .hdr in a `capture/` folder that is not one of the two
  # references standing beside it — the same shape discover_capture() assumes.
  # Nothing under a whiteref/ folder is a capture of its own: it is a reference
  # copied into the capture above it, and a copy that carries a full scan of
  # the tile would otherwise add a row per core it was copied into.
  hdrs <- hdrs[
    basename(dirname(hdrs)) == "capture" &
      !grepl("^(WHITEREF|DARKREF)_", basename(hdrs), ignore.case = TRUE) &
      !grepl("/whiteref/", hdrs, ignore.case = TRUE)
  ]

  # One row per capture, not one per path that reaches it. list.files() walks
  # through a Windows junction (and a symlink) without saying so, so a working
  # tree that links back into the archive lists every capture twice and the
  # unlogged count — the number this panel exists to report — doubles with it.
  # normalizePath() resolves the link to what it points at, which makes the two
  # paths the same string.
  hdrs <- unique(normalizePath(hdrs, winslash = "/", mustWork = FALSE))

  records <- purrr::map(hdrs, \(path) {
    hdr <- parse_hdr(path)
    cap <- discover_capture(path)
    name <- tools::file_path_sans_ext(basename(path))

    # The Scan panel's own save convention: <scan root>/<name>.yaml. Reading it
    # back is what makes this an inventory rather than a file listing.
    sidecar <- file.path(cap[["scan_root"]], paste0(name, ".yaml"))

    wr <- find_wr_session(cap[["scan_root"]])

    list(
      path = path,
      name = name,
      scan_root = cap[["scan_root"]],
      hdr = hdr,
      white = !is.null(cap[["white"]]),
      dark = !is.null(cap[["dark"]]),
      log = !is.null(cap[["log"]]),
      is_wr = wr_session_name(name),
      wr_session = wr[["names"]],
      wr_rule = wr[["rule"]],
      # The white-reference session's own integration time — the value a
      # poisoned reference betrays itself by (30 ms among 3 ms ones).
      wr_et = if (is.null(wr[["white_hdr"]])) {
        NA_real_
      } else {
        parse_hdr(wr[["white_hdr"]])[["tint"]]
      },
      sidecar = if (file.exists(sidecar)) sidecar else NULL
    )
  })

  # Chronological, by what the header says rather than by what the folder is
  # called: the operator's index into a day is the order the scans were taken.
  # A capture whose header gives no date sorts to the end rather than to the
  # front, where it would look like the first scan of the session — and it is
  # sorted there by a flag rather than by a high sentinel character, because
  # where such a character lands depends on the collation R happens to be
  # running under. The dates themselves are ISO, so they sort as text.
  undated <- purrr::map_lgl(records, \(r) {
    date <- r[["hdr"]][["acquisition_date"]]
    is.null(date) || is.na(date)
  })

  keys <- purrr::map_chr(records, \(r) {
    date <- r[["hdr"]][["acquisition_date"]]
    if (is.null(date) || is.na(date)) {
      return("")
    }
    time <- r[["hdr"]][["start_time"]]
    paste(date, if (is.na(time)) "" else time)
  })

  flag_odd(records[order(undated, keys)])
}

# terra refuses an ENVI .hdr path outright ("the data file should be selected
# instead"), so every raster read goes through the binary sibling. Lumo writes
# .raw; the fallback covers a vendor writing the same stem under another
# extension. NULL when nothing sits beside the header.
envi_data <- function(hdr_path) {
  candidate <- sub("\\.hdr$", ".raw", hdr_path, ignore.case = TRUE)
  if (file.exists(candidate)) {
    return(candidate)
  }

  stem <- tools::file_path_sans_ext(basename(hdr_path))
  siblings <- list.files(dirname(hdr_path), full.names = TRUE)
  hits <- siblings[
    tools::file_path_sans_ext(basename(siblings)) == stem &
      !grepl("\\.(hdr|log)$", siblings, ignore.case = TRUE)
  ]

  if (length(hits) == 0) NULL else hits[[1]]
}

# The composites HSItools::hsi_calc_preview() offers, resolved here against the
# header wavelengths: the screening preview is raw DN with no references, so
# hsi_calc_preview() itself — which calibrates to reflectance — does not apply.
PREVIEW_COMPOSITES <- list(RGB = c(650, 550, 450), SWIR = c(1650, 1100, 2200))

# Screening every Nth band costs proportionally less time and undercounts only
# slightly: a clipped pixel clips across dozens of neighbouring bands, so any of
# these steps still lands inside almost every run. Measured on a sparsely
# saturated GKUT VNIR region (0.4794% of pixels), a step of 8 recovered 97.5% of
# the count in an eighth of the time, and a step of 32 still recovered 96.2%.
# The result is always a lower bound — a subset can miss a saturated pixel but
# never invent one.
BAND_STEPS <- c(
  "all" = "1",
  "2nd" = "2",
  "4th" = "4",
  "8th" = "8",
  "16th" = "16"
)

# Target grid for the saturation map. A percentage cannot distinguish a hot pixel
# column from a blown tray rail, and that distinction is the recapture decision:
# clipping on the sediment means recapture, clipping on the rail means draw the
# region of interest tighter. The map costs nothing because the mask is already
# computed in order to be counted — aggregating it with fun = "sum" yields the
# same count (verified identical, ragged factors included) and the grid falls out
# of the same read. Sized to the preview it overlays, not to the data.
MAP_LINES <- 600
MAP_SAMPLES <- 160

# The clipped-fraction wash, as the visual language's bad-reading red. Alpha runs
# with the square root of the fraction because a cell can cover several hundred
# pixels: under a linear ramp a lone hot pixel would be invisible, which is the
# one case the operator most needs to tell apart from real overexposure.
MAP_RGB <- c(122, 71, 78)
MAP_ALPHA_FLOOR <- 0.2
MAP_ALPHA_RANGE <- 0.7

# How a white-reference session announces itself in a scan folder's name. The
# session is separate because the WHITEREF sibling inside a capture is taken at
# the specimen's integration time and clips by design, so the usable reference
# is this other scan.
#
# Lab rule (2026-09-19): the dataset name is `WR_` and the date, so Lumo writes
# `WR_2026-09-19_<time>` — what every session since July 2026 is already called.
# The originals live in <country>/_WHITEREF/<sensor>/ and a copy goes into each
# capture's whiteref/. The archive before that marks the session in every
# imaginable way, mostly after the core (`GKUT25_01_WR_<timestamp>`), so this
# matches WR as a *token* rather than at a fixed position — any case, bounded by
# an underscore, a hyphen or the ends of the name — while still refusing the
# letters inside a word: a core from Wrocław does not become a white reference.
WR_SESSION_MARK <- "(^|[_-])WR([_-]|$)"

wr_session_name <- function(x) grepl(WR_SESSION_MARK, x, ignore.case = TRUE)

# Frame counts run to five digits, and they are read at a glance off a screen
# beside an instrument. Spaced, and never in scientific notation, which is what
# format() reaches for on a plain double.
fmt_count <- function(n) {
  format(n, big.mark = " ", scientific = FALSE, trim = TRUE)
}

# How closely a capture's Start/Stop duration must match a frame count to count as
# evidence (clock_gap()). Clean archive captures scatter within ±0.8 s.
CLOCK_TOLERANCE_S <- 1

# The sample tray's own scale, across the scan. Its middle is fixed by the rig
# whatever the lens or table height; where the camera looks is not. On the
# VNIR calibration scans the middle pixel column read 93 to 95.4 mm, so the
# margin covers the camera being off centre by up to 6 mm either way. SWIR has
# not been measured.
TRAY_WIDTH_MM <- 180
TRAY_CENTRE_MM <- 90
TRAY_MARGIN_MM <- 6

# The cold reminders, shown on the Scan panel while no capture is loaded.
#
# Reminders, deliberately, and not a checklist: nothing here is ticked, counted
# or stored. The things that get forgotten are the ones done before any scan
# exists — the label left off the tray, the exposure set by eye in Lumo, the
# motor walked by hand — and at that moment the app has no header, no capture
# and no state to check any of it against. Prose is the only instrument
# available, so prose is what this is.
#
# It lives in the empty state rather than behind a button or a modal: it is
# there because nothing is loaded, and it goes when something is. There is
# nothing to dismiss, so there is nothing to learn to click past.
#
# Where the app *can* judge something it is not restated here — clipping belongs
# to the Saturation panel and unwritten sidecars to the Inventory, and a second
# copy of either could only drift from the first.
COLD_REMINDERS <- list(
  list(
    when = "Before the first scan",
    items = list(
      # First because it is the only item with a measured cause behind it: the
      # SWIR captures that lost exactly 925 frames did so while Windows Update's
      # BITS service was active (2026-09-19, event 7040 inside the drop window).
      # Active hours do not help — they stop restarts, not downloads.
      "Pause Windows Update on the scan PC. Background update downloads starve the recorder and drop frames; active hours alone do not stop them.",
      sprintf(
        "Centre the sample on the %g mm mark, the middle of the sample tray. The camera's middle can be a few mm off, so leave about %g mm spare on each side.",
        TRAY_CENTRE_MM,
        TRAY_MARGIN_MM
      ),
      "Place the label in the frame.",
      "Set the zoom, then note the camera and stage positions — recorded once for the whole session.",
      "Walk the motor by hand to the start and the end of the target. Those two positions are the scan.",
      "Set the integration time in Lumo and watch the live signal stay off 100%. A reading pinned at the ceiling carries no information, so leave the detector room.",
      "Set the capture folder, dataset name and operator now — they carry across every capture in the session."
    )
  ),
  list(
    when = "Before you keep a scan",
    items = list(
      "Check the field of view against the ideal this panel derives. Square pixels come from the FOV, not from a nominal number.",
      "Screen for clipping on the Saturation panel, and look at where it clips, not only how much.",
      "Record the motor start and stop for this capture."
    )
  ),
  list(
    when = "Before you leave",
    items = list(
      "Run a separate white-reference session at a lower integration time. Give it the dataset name WR_ followed by the date, as in WR_2026-09-19, and keep the original in the _WHITEREF folder.",
      "Copy that session into a whiteref folder beside each capture's capture folder, so each capture carries both exposures: the matched one at the specimen's integration time and the unsaturated one from the WR session.",
      "Write a sidecar for every capture. The Inventory panel counts the ones you have not."
    )
  )
)

# The scan's five numbers and the band count are all short — the widest real
# value is a five-digit line count — so the fields are sized to the numbers they
# hold rather than to the column they sit in. Wide enough that the longest label
# ("Samples (cols)") still fits on one line.
NUMERIC_FIELD_WIDTH <- "140px"

# Names, ids and prefixes. Wide enough for an operator's name, narrow enough
# that four sit on one row of a half-width column.
TEXT_FIELD_WIDTH <- "200px"

# The acquisition numerics hold values as short as `1`, but their labels do not:
# "Spectral resolution (nm)" needs 201px against a 140px field, and seven of the
# eleven wrapped onto a second line. A wrapped label costs 24px of height on
# every field in the row, which is more than the narrow box ever saved — so
# these are sized to the label rather than to the number.
LABELLED_FIELD_WIDTH <- "205px"

# The one non-white surface in the app: the page behind the cards, the closed
# accordion bars, and the input fields. Named because it is used in several
# places that must not drift apart.
SURFACE_GROUND <- "#edeff1"

# Specim objectives: OL50 and OLE18.5 on the VNIR camera, OLES30 and OLESMacro
# on the SWIR. Spelled exactly as in Lumo's calibration-pack file names, which is
# where the lens is matched from (case-sensitively) and the one spelling the
# whole ecosystem uses.
LENS_BY_SENSOR <- list(
  VNIR = c("OL50", "OLE18.5"),
  SWIR = c("OLES30", "OLESMacro")
)

# Every objective the app knows, for matching against a calibration pack name.
LENS_KNOWN <- unlist(LENS_BY_SENSOR, use.names = FALSE)

# The escape hatch. VNIR and SWIR are spectral ranges, so the sensor list is
# genuinely closed whatever camera the lab buys — but objective names are vendor
# hardware, and the lab has non-Specim data. Offering only the four Specim
# optics would force a wrong answer on a HySpex capture, so "Other" reveals a
# free-text field. Deliberate and visible, rather than a box that silently
# accepts anything.
LENS_OTHER <- "Other…"

# Both cameras are 16-bit. The screen limit is a percentage of this ceiling
# rather than the ceiling itself: detector response compresses before it clips,
# so an exact-ceiling test understates the damaged region.
SATURATION_CEILING <- 65535

# Brush rectangle -> a terra extent on the capture grid, or NULL for full frame.
# The preview is drawn with the long axis horizontal, so display x is the line
# index and display y the sample index, sample 1 at the top. terra's grid for an
# extent-less raster is the other way round — x is the sample, y is the line
# counted up from the last one — hence the swap and the flip.
brush_window <- function(brush, n_line, n_sample) {
  if (is.null(brush)) {
    return(NULL)
  }

  clamp <- \(v, hi) min(max(v, 0), hi)

  x_min <- clamp(brush[["ymin"]], n_sample)
  x_max <- clamp(brush[["ymax"]], n_sample)
  y_min <- n_line - clamp(brush[["xmax"]], n_line)
  y_max <- n_line - clamp(brush[["xmin"]], n_line)

  # A click rather than a drag leaves no area to window.
  if (x_max - x_min < 1 || y_max - y_min < 1) {
    return(NULL)
  }

  terra::ext(x_min, x_max, y_min, y_max)
}

# Three-tier aspect ratio classification -> list(theme, icon, label)
ratio_tier <- function(ratio) {
  if (is.na(ratio)) {
    return(list(theme = "secondary", icon = "square", label = "\u2014"))
  }
  if (ratio >= 0.95 && ratio <= 1.05) {
    return(list(
      theme = "success",
      icon = "check-square",
      label = "\u2713 Square pixels"
    ))
  }
  if (ratio >= 0.90 && ratio <= 1.10) {
    return(list(
      theme = "warning",
      icon = "exclamation-square",
      label = "\u26a0 Nearly square \u2014 check"
    ))
  }
  list(
    theme = "danger",
    icon = "x-square",
    label = "\u2717 Not square \u2014 adjust FOV"
  )
}

# Fields stable across a scanning session: carried between saves, blanked by
# "Clear session". Split by input type so updates use the right fn. Three more
# session-stable fields are handled separately in the clear: sensor_type and
# lens are selectizes, and manufacturer resets to its "Specim" default rather
# than to blank.
SESSION_TEXT <- c(
  "session_id",
  "operator",
  "campaign_prefix",
  "dataset_name"
)
SESSION_NUMERIC <- c(
  "fov_mm",
  "et_target_ms",
  "et_white_ms",
  "spectral_binning",
  "spatial_binning",
  "camera_position_mm",
  "stage_position_mm"
)

# Per-capture fields: blanked after a successful save (session-stable ones stay).
# xres, yres and aspect_ratio are absent by design — they are derived from the
# scan, never typed, so there is nothing to reset.
PER_CAPTURE_TEXT <- c("name")
PER_CAPTURE_NUMERIC <- c(
  "target_start_mm",
  "target_stop_mm",
  "scanning_speed_mm_s",
  "nrow",
  "ncol",
  "nlyr",
  "frame_rate_hz",
  "spectral_resolution_nm",
  "dropped_frames",
  "gcp_count"
)

# Review-editor field typing. Every numeric sidecar field, reused from the Scan
# form's own lists plus the three derived values (xres/yres/aspect_ratio) that
# are never typed there; anything else scalar is text. wavelengths/fwhm are
# vectors and schema_version is a protocol invariant, so all three are shown
# read-only and carried through a save untouched.
REVIEW_NUMERIC <- c(
  SESSION_NUMERIC,
  PER_CAPTURE_NUMERIC,
  "xres",
  "yres",
  "aspect_ratio"
)
REVIEW_READONLY <- c("schema_version", "wavelengths", "fwhm")

# A labelled group of fields. Grouping and collapsing are separate things: the
# labelled boundary is what an operator navigates by, while the collapsing cost
# four 52px headers and a click before anything could be typed — and it existed
# only to contain a height that came from fields three times wider than their
# own content.
field_group <- function(title, icon, ...) {
  shiny::div(
    class = "mb-4",
    shiny::div(
      class = "d-flex align-items-center gap-2 mb-2 pb-1 border-bottom",
      bsicons::bs_icon(icon, class = "text-primary"),
      shiny::strong(title)
    ),
    ...
  )
}

# The objectives a sensor offers, plus the escape hatch. Before a sensor is
# picked there is nothing to offer but the hatch.
lens_choices <- function(sensor) {
  known <- if (length(sensor) == 1 && sensor %in% names(LENS_BY_SENSOR)) {
    LENS_BY_SENSOR[[sensor]]
  } else {
    character(0)
  }
  c(known, LENS_OTHER)
}

# Blank -> NULL: hsi_create_metadata() wants NULL for absent fields, never "" or NA
# (a blank numericInput returns logical NA, so test is.na() before type).
nz <- function(v) {
  if (is.null(v) || length(v) == 0) {
    return(NULL)
  }
  if (length(v) == 1 && is.na(v)) {
    return(NULL)
  }
  if (is.character(v)) {
    v <- trimws(v)
    if (!nzchar(v)) {
      return(NULL)
    }
  }
  v
}

# Camera + lens calibrations for the Setup tab, one row per objective, every
# length in mm: FOV = a + b × (holder − table). Shipped with the package so the
# native app can take a copy. lens_serial is text — 042102 keeps its leading
# zero. Read relative to the app folder, which runApp() makes the working
# directory: extdata sits beside app both in the installed package and in the
# source tree's inst/, so one path serves both. A missing file leaves the tab
# with nothing to offer rather than stopping the app.
LENSES <- local({
  path <- file.path("..", "extdata", "lenses.csv")
  if (!file.exists(path)) {
    return(NULL)
  }
  utils::read.csv(path, colClasses = c(lens_serial = "character"))
})

# "VNIR · OLE18.5", with the status appended when it is anything but validated,
# so a provisional calibration is visible at the moment it is picked.
setup_lens_choices <- function(lenses) {
  if (is.null(lenses) || nrow(lenses) == 0) {
    return(character(0))
  }
  status <- ifelse(
    lenses$status == "validated",
    "",
    paste0(" (", lenses$status, ")")
  )
  stats::setNames(
    as.character(seq_len(nrow(lenses))),
    paste0(lenses$camera, " \u00b7 ", lenses$lens, status)
  )
}

# The Setup tab's whole calculation: where to put the camera and what to type
# into Lumo. `lens` is one LENSES row; `aim` is "fov", "pixel" or "holder", with
# `value` in mm, µm or mm. `fps` NULL means automatic. NULL until the inputs it
# needs are there. Kept free of Shiny so it can be checked on its own.
setup_plan <- function(
  lens,
  table_mm,
  aim,
  value,
  exposure_ms,
  fps = NULL,
  start_mm = NULL,
  stop_mm = NULL
) {
  if (
    is.null(lens) ||
      is.null(table_mm) ||
      is.null(value) ||
      is.null(exposure_ms) ||
      # A holder of 0 mm is a real position (the VNIR's lowest); an FOV or a
      # pixel size of 0 is not.
      (aim != "holder" && value <= 0) ||
      exposure_ms <= 0 ||
      (!is.null(fps) && fps <= 0)
  ) {
    return(NULL)
  }

  warn <- \(level, text) list(level = level, text = text)
  warnings <- list()
  if (lens$status != "validated") {
    warnings <- c(
      warnings,
      list(warn(
        "warning",
        paste0(
          "This calibration is ",
          lens$status,
          " (",
          lens$calibrated,
          ")."
        )
      ))
    )
  }
  if (table_mm < lens$table_min_mm || table_mm > lens$table_max_mm) {
    warnings <- c(
      warnings,
      list(warn(
        "danger",
        sprintf(
          "Table outside its range, %g to %g mm.",
          lens$table_min_mm,
          lens$table_max_mm
        )
      ))
    )
  }

  # The holder is set on a ruler read to the mm, so it is rounded first and the
  # FOV worked back from it: the FOV typed into Lumo is the one the camera will
  # really see, not the one asked for.
  holder_mm <- if (aim == "holder") {
    round(value)
  } else {
    target <- if (aim == "pixel") value * lens$samples / 1000 else value
    round(table_mm + (target - lens$a_mm) / lens$b_mm_per_mm)
  }
  fov_mm <- lens$a_mm + lens$b_mm_per_mm * (holder_mm - table_mm)

  if (holder_mm < lens$holder_min_mm || holder_mm > lens$holder_max_mm) {
    warnings <- c(
      warnings,
      list(warn(
        "danger",
        sprintf(
          "Holder outside its range, %g to %g mm.",
          lens$holder_min_mm,
          lens$holder_max_mm
        )
      ))
    )
  }
  if (fov_mm <= 0) {
    return(list(
      holder_mm = holder_mm,
      fov_mm = fov_mm,
      warnings = c(
        warnings,
        list(warn("danger", "No usable field of view here."))
      )
    ))
  }
  if (fov_mm < lens$fov_min_mm || fov_mm > lens$fov_max_mm) {
    warnings <- c(
      warnings,
      list(warn(
        "warning",
        sprintf(
          "FOV outside the calibrated %g to %g mm; the rule is extrapolated.",
          lens$fov_min_mm,
          lens$fov_max_mm
        )
      ))
    )
  }

  pixel_mm <- fov_mm / lens$samples

  # Highest rate: what the exposure leaves room for, capped where the camera is
  # known to start dropping frames. Lowest: below it the tray cannot crawl
  # slowly enough to keep the pixels square.
  fps_hi <- 1000 / (exposure_ms + lens$readout_ms)
  if (!is.na(lens$fps_max)) {
    fps_hi <- min(fps_hi, lens$fps_max)
  }
  fps_lo <- lens$tray_speed_min_mm_s / pixel_mm

  fps_auto <- is.null(fps)
  if (fps_auto) {
    fps <- if (fps_hi >= 5) floor(fps_hi / 5) * 5 else floor(fps_hi * 10) / 10
    # A narrow FOV can leave no multiple of 5 inside the window, only a finer step.
    if (fps < fps_lo && fps_lo <= fps_hi) {
      fps <- floor(fps_hi)
      if (fps < fps_lo) {
        fps <- floor(fps_hi * 10) / 10
      }
    }
  }

  if (!is.na(lens$exposure_min_ms) && exposure_ms < lens$exposure_min_ms) {
    warnings <- c(
      warnings,
      list(warn(
        "danger",
        sprintf(
          "Exposure below the camera minimum of %g ms.",
          lens$exposure_min_ms
        )
      ))
    )
  }
  if (fps_lo > fps_hi) {
    warnings <- c(
      warnings,
      list(warn(
        "danger",
        "No frame rate gives square pixels: shorten the exposure or widen the FOV."
      ))
    )
  } else if (!fps_auto && fps > fps_hi) {
    warnings <- c(
      warnings,
      list(warn(
        "danger",
        sprintf(
          "Frame rate above the highest allowed, %.1f Hz.",
          fps_hi
        )
      ))
    )
  } else if (!fps_auto && fps < fps_lo) {
    warnings <- c(
      warnings,
      list(warn(
        "warning",
        sprintf(
          "Frame rate below %.1f Hz: the tray holds its slowest speed and the pixels stretch along the scan.",
          fps_lo
        )
      ))
    )
  }

  speed_mm_s <- pixel_mm * fps
  length_mm <- if (is.null(start_mm) || is.null(stop_mm)) {
    NA_real_
  } else {
    abs(stop_mm - start_mm)
  }

  list(
    holder_mm = holder_mm,
    fov_mm = fov_mm,
    pixel_um = pixel_mm * 1000,
    fps_hz = fps,
    fps_auto = fps_auto,
    fps_lo = fps_lo,
    fps_hi = fps_hi,
    et_max_rate_ms = 1000 / fps - lens$readout_ms,
    et_max_square_ms = 1000 / fps_lo - lens$readout_ms,
    speed_mm_s = speed_mm_s,
    time_s = length_mm / speed_mm_s,
    warnings = warnings
  )
}

# How the two heights are read, shown on request from the Setup tab. The pictures
# are in inst/app/www, so the native app can take the same files.
HEIGHT_PICTURES <- list(
  list(
    file = "height-holder-zero.jpg",
    title = "Camera holder: zero",
    text = "The scale starts at the top edge of the metal strip at the bottom of the rail."
  ),
  list(
    file = "height-holder-reading.jpg",
    title = "Camera holder: reading",
    text = "Read the bottom edge of the holder. Here it is at 200 mm."
  ),
  list(
    file = "height-table-reading.jpg",
    title = "Table: reading",
    text = "Measure from the bottom of the grey block to the top of the table. Here it is at 76 mm."
  )
)

heights_dialog <- function() {
  shiny::modalDialog(
    title = "How to read the heights",
    size = "xl",
    easyClose = TRUE,
    footer = shiny::modalButton("Close"),
    shiny::div(
      class = "row g-3",
      purrr::map(HEIGHT_PICTURES, \(p) {
        shiny::div(
          class = "col-12 col-md-4",
          shiny::img(src = p$file, alt = p$text, class = "img-fluid rounded"),
          shiny::div(class = "fw-semibold mt-2", p$title),
          shiny::div(class = "small text-muted", p$text)
        )
      })
    )
  )
}

# What of the tray an FOV takes in, in tray mm: `sure` is in view wherever the
# camera sits within the margin, `maybe` is the most it could see. Guidance
# only. NULL when the FOV is no wider than the two margins.
tray_view <- function(fov_mm) {
  if (fov_mm <= 2 * TRAY_MARGIN_MM) {
    return(NULL)
  }
  half <- fov_mm / 2
  sure <- TRAY_CENTRE_MM + c(-1, 1) * (half - TRAY_MARGIN_MM)
  maybe <- TRAY_CENTRE_MM + c(-1, 1) * (half + TRAY_MARGIN_MM)

  text <- if (sure[[1]] <= 0 && sure[[2]] >= TRAY_WIDTH_MM) {
    "The whole tray is in view."
  } else {
    # Rounded inwards, so the text never promises more than the picture.
    from <- ceiling(sure[[1]])
    to <- floor(sure[[2]])
    sprintf(
      "Centre the sample on %g mm. Up to %g mm wide fits: %g to %g mm.",
      TRAY_CENTRE_MM,
      to - from,
      from,
      to
    )
  }
  list(sure = sure, maybe = maybe, text = text)
}

# tray_view() drawn: the tray from above, its scale, and the FOV shaded over it.
tray_picture <- function(view) {
  # 1 mm is 3 units; the bands stop a little past the tray, where an FOV wider
  # than the tray would otherwise run off the drawing.
  overhang <- 8
  x <- \(mm) (mm + overhang) * 3
  tags <- shiny::tags

  band <- \(range, opacity) {
    range <- pmin(pmax(range, -overhang), TRAY_WIDTH_MM + overhang)
    tags$rect(
      x = x(range[[1]]),
      y = 22,
      width = diff(range) * 3,
      height = 58,
      fill = "var(--bs-primary)",
      `fill-opacity` = opacity
    )
  }
  tick <- \(mm) {
    tags$line(
      x1 = x(mm),
      x2 = x(mm),
      y1 = 80,
      y2 = if (mm %% 10 == 0) 72 else 76,
      stroke = "#6c757d"
    )
  }
  label <- \(mm) {
    tags$text(
      x = x(mm),
      y = 95,
      `text-anchor` = "middle",
      `font-size` = 14,
      fill = "#6c757d",
      mm
    )
  }
  key <- \(opacity, text) {
    shiny::span(
      class = "me-3",
      shiny::span(
        class = "d-inline-block me-1 bg-primary",
        style = sprintf("width: 14px; height: 10px; opacity: %g;", opacity)
      ),
      text
    )
  }

  shiny::div(
    class = "border-top pt-2 mt-2",
    shiny::div(class = "small text-muted", "Sample tray from above (mm)"),
    tags$svg(
      viewBox = sprintf("0 0 %g 100", (TRAY_WIDTH_MM + 2 * overhang) * 3),
      style = "display: block; width: 100%; max-width: 680px;",
      role = "img",
      `aria-label` = view$text,
      tags$rect(
        x = x(0),
        y = 28,
        width = TRAY_WIDTH_MM * 3,
        height = 52,
        fill = SURFACE_GROUND,
        stroke = "#adb5bd"
      ),
      band(view$maybe, 0.18),
      band(view$sure, 0.28),
      purrr::map(seq(0, TRAY_WIDTH_MM, by = 5), tick),
      purrr::map(seq(0, TRAY_WIDTH_MM, by = 20), label),
      tags$line(
        x1 = x(TRAY_CENTRE_MM),
        x2 = x(TRAY_CENTRE_MM),
        y1 = 16,
        y2 = 80,
        stroke = "#212529",
        `stroke-width` = 1.5
      ),
      tags$text(
        x = x(TRAY_CENTRE_MM),
        y = 13,
        `text-anchor` = "middle",
        `font-size` = 15,
        `font-weight` = 600,
        fill = "#212529",
        TRAY_CENTRE_MM
      )
    ),
    # Where the two bands overlap their opacities add up.
    shiny::div(
      class = "small text-muted my-1",
      key(0.41, "In view"),
      key(0.18, "May be cut off")
    ),
    shiny::div(view$text)
  )
}

# The Ruler page's two rulers. `degree` is the polynomial fitted to mm against
# pixel: a cubic across, because the lenses distort symmetrically and the pixel
# size changes over the width; a straight line along, where there is no lens,
# only the tray moving between frames.
RULERS <- list(
  across = list(degree = 3, axis = "col", pixel = "Column"),
  along = list(degree = 1, axis = "line", pixel = "Line")
)

# One band with good ruler contrast per camera, the same on every scan (nm). In
# the green, red print is as dark as black print; at 650 nm it vanishes, and with
# it every 10 cm number on a tape. No SWIR band shows red print. A capture whose
# bands all lie below the maximum is VNIR.
RULER_BAND_NM <- c(VNIR = 550, SWIR = 1300)
RULER_VNIR_MAX_NM <- 1100

# Residuals below this many pixels are click noise and never flagged; a misread
# number is tens of pixels off.
RULER_FLAG_PX <- 1

# How far, in %, the ruler may be from the logged geometry before the difference
# turns amber. Along is the aspect tolerance of the lab's calibration protocol.
# Across is looser, because height moves the FOV: 1 mm of holder or ruler height
# is already about 0.5% with OLE18.5. Shown only; it never stops a save.
RULER_CHECK_PCT <- c(across = 1, along = 0.5)

# marks.csv has one row per clicked mark. CalMarker writes the same columns, so
# they must not change.
MARKS_CSV_HEADER <- "scan_id,band_nm,row_or_col,mark_mm,pixel,clicked_by,note"

# Appends marks to a marks.csv, starting the file if there is none. `row_or_col`
# is where the mark sits on the other axis. One scan can carry both rulers, so
# `note` says which one a mark is on. A file with other columns, such as one Excel
# has saved with semicolons, is refused rather than mixed.
append_marks <- function(path, scan_id, band_nm, clicked_by, marks) {
  # Excel holds on to a file it has open.
  opened <- \(x) {
    tryCatch(
      suppressWarnings(x),
      error = \(e) stop("Cannot write ", path, ". Is it open in Excel?")
    )
  }
  is_new <- !file.exists(path) || file.size(path) == 0
  if (
    !is_new &&
      !identical(opened(readLines(path, n = 1, warn = FALSE)), MARKS_CSV_HEADER)
  ) {
    stop(path, " does not have the columns of a marks file. Nothing was added.")
  }

  text <- \(x) {
    if (grepl("[,\"]", x)) paste0("\"", gsub("\"", "\"\"", x), "\"") else x
  }
  across <- marks$ruler == "across"
  rows <- sprintf(
    "%s,%.1f,%.0f,%s,%.1f,%s,%s",
    text(scan_id),
    band_nm,
    ifelse(across, marks$line, marks$col),
    as.character(round(marks$mm, 3)),
    ifelse(across, marks$col, marks$line),
    text(clicked_by),
    marks$ruler
  )

  con <- opened(file(path, open = "ab"))
  on.exit(close(con))
  writeLines(
    enc2utf8(c(if (is_new) MARKS_CSV_HEADER, rows)),
    con,
    sep = "\r\n",
    useBytes = TRUE
  )
}

# Least-squares fit of the printed mm against pixel position. `size` is the
# number of pixels on that axis; the length is read from the outer edge of the
# first pixel to the outer edge of the last. NULL until there are enough marks to
# pin the polynomial down.
ruler_fit <- function(mm, pixel, size, degree) {
  n <- length(mm)
  n_term <- degree + 1
  if (n < n_term) {
    return(NULL)
  }

  # Position scaled so the image edges sit at -1 and 1, which keeps the cubic
  # well conditioned.
  half <- size / 2
  scaled <- (pixel - (size - 1) / 2) / half
  powers <- \(v) outer(v, 0:degree, `^`)

  q <- qr(powers(scaled))
  if (q$rank < n_term) {
    return(NULL)
  }
  beta <- qr.coef(q, mm)

  resid_mm <- mm - drop(powers(scaled) %*% beta)
  # Local pixel size at each mark, in mm: the derivative of the polynomial.
  slope <- outer(scaled, 0:degree, \(v, p) p * v^pmax(p - 1, 0))
  resid_px <- resid_mm / (abs(drop(slope %*% beta)) / half)

  edges <- drop(powers(1) - powers(-1))
  length_mm <- abs(sum(edges * beta))

  # An exact fit leaves nothing to estimate the error from.
  df <- n - n_term
  if (df > 0) {
    variance <- sum(resid_mm^2) / df
    unscaled <- chol2inv(qr.R(q))
    length_se <- sqrt(variance * drop(edges %*% unscaled %*% edges))
    sd_px <- sqrt(sum(resid_px^2) / df)
  } else {
    length_se <- NA_real_
    sd_px <- NA_real_
  }

  # A misread number stands out from the rest, but only once a few marks beyond
  # the fitted terms agree with each other.
  flagged <- if (n < n_term + 2) {
    rep(FALSE, n)
  } else {
    abs(resid_mm) > 3 * stats::median(abs(resid_mm)) &
      abs(resid_px) > RULER_FLAG_PX
  }

  list(
    length_mm = length_mm,
    length_se = length_se,
    um_per_px = length_mm * 1000 / size,
    um_per_px_se = length_se * 1000 / size,
    resid_px = resid_px,
    sd_px = sd_px,
    flagged = flagged,
    # Share of the axis the marks cover, first to last.
    span = diff(range(pixel)) / (size - 1)
  )
}

# The pixels one axis of the zoomed view shows, as c(from, to) in image units.
# Kept inside the image; an image narrower than the view is centred in it.
ruler_window <- function(centre, width, size) {
  from <- if (width >= size) {
    (size - width) / 2
  } else {
    min(max(centre - width / 2, 0), size - width)
  }
  c(from, from + width)
}

# One raw band as a grey raster image, stretched between its 1st and 99th
# percentile. Display only.
ruler_grey <- function(m) {
  limits <- stats::quantile(m, c(0.01, 0.99), na.rm = TRUE, names = FALSE)
  v <- (m - limits[[1]]) / max(limits[[2]] - limits[[1]], 1)
  v[is.na(v)] <- 0
  grDevices::as.raster(pmin(pmax(v, 0), 1))
}

# ==========================================================================
# UI — one scan panel, plus Review
# ==========================================================================

ui <- bslib::page_navbar(
  # Named so the Inventory's Load button can hand the operator over to the Scan
  # panel it just filled in.
  id = "main_nav",
  # A dark slate for the frame: the colours are kept for what the operator acts
  # on or has to notice.
  navbar_options = bslib::navbar_options(bg = "#2E3A4D"),

  # Displayed as HSIcal to sit with HSItools; the package itself stays `hsical`.
  # The HSItools hex, left of the name, sized to the brand text. Served from
  # inst/app/www, which Shiny publishes at the app root.
  title = shiny::tagList(
    shiny::img(
      src = "hsitools-logo.png",
      alt = "",
      height = "28px",
      class = "me-2 align-text-bottom"
    ),
    "HSIcal"
  ),
  # Square corners and no drop shadows: the cards are here to group fields on an
  # instrument panel, not to float above a dashboard. The shadow is dropped with
  # bslib's own `bslib-card-box-shadow-none` class on each card rather than by
  # hand, because that class also restores the card border — bslib leaves the
  # border transparent and lets the shadow do the separating, so removing only
  # the shadow would leave the cards with no edge at all.
  theme = bslib::bs_theme(
    version = 5,
    # Blue is the app's accent: buttons and derived numbers. Readings with a
    # verdict are green, amber or red, and red is also the destructive button.
    # Every one clears WCAG AA with white text (4.9:1 or more). The green leans
    # to blue and the red is darker than the amber, so that the three stay apart
    # for red-green colour blindness; an icon or a word always goes with them.
    primary = "#1F5FA8",
    success = "#157A5B",
    warning = "#9A6700",
    danger = "#9B1C2E",
    # Square everything: `border-radius` covers the form controls, `card-border-
    # radius` is needed on top of it because bslib rounds cards to 8px of its own
    # accord. The card border replaces the shadow as the thing that separates one
    # panel from the next, so it is a solid grey rather than bslib's 10%-alpha
    # tint, which all but disappears on white.
    "border-radius" = "0",
    "card-border-radius" = "0",
    "card-border-color" = "#ced4da",
    # White cards on a white page left nothing to separate one panel from the
    # next once the shadows went. A near-white ground does that structural work
    # without spending any colour on it. Two surfaces only, used consistently:
    # the ground for the page, the accordion's closed header bars and the input
    # fields; white for anything holding content.
    #
    # The accordion needs both variables. Bootstrap derives the header bar from
    # `accordion-bg`, so leaving it at the ground colour tinted the open body
    # too — and grey fields on a grey body have no contrast at all, which is the
    # one place this scheme fell over.
    "body-bg" = SURFACE_GROUND,
    "card-bg" = "#ffffff",
    "accordion-bg" = "#ffffff",
    "accordion-button-bg" = SURFACE_GROUND
  ) |>
    # Notifications land bottom-right by default, which on a rig screen is where
    # nobody is looking. Centred and enlarged, because everything this app says
    # is a correction the operator has to act on before the next scan.
    bslib::bs_add_rules(
      c(
        # Verdict backgrounds, set by hand: the ones Bootstrap mixes come out too
        # close to each other. They do not follow the theme colours, so change
        # them together.
        ".alert-success { --bs-alert-bg: #E0F2EB; }
       .alert-warning { --bs-alert-bg: #FCF0D8; }
       .alert-danger  { --bs-alert-bg: #FBE3E6; }",
        # The tabs are the app's top-level navigation and rendered at the same
        # 14px as the field labels beneath them. Set here rather than through
        # `nav-link-font-size` / `nav-link-font-weight`, which bslib overrides
        # downstream of the theme — the variables took, the styling did not.
        ".navbar .navbar-nav .nav-link {
         font-size: 1.05rem;
         font-weight: 500;
       }
       .navbar .navbar-nav .nav-link.active {
         font-weight: 700;
       }
       /* Card headers ship with 4px of vertical padding, which put the load
          button hard against the card's own top border. bslib halves the
          variable in a `padding-block` shorthand at `.bslib-card .card-header`,
          so this has to out-specify that rule and use the same property — a
          longhand `padding-top` loses to it, and `card-cap-padding-y` arrives
          halved (0.75rem in gave 6px out). */
       .card.bslib-card > .card-header {
         padding-block: 0.75rem;
       }
       /* The first card sat hard against the navbar. */
       .container-fluid > .tab-content {
         padding-top: 0.75rem;
       }
       /* bslib gives every card `overflow: auto`, which makes the card itself
          the scroll container — and a footer cannot stick to a box that never
          scrolls. Letting this one overflow visibly hands the job back to the
          page, which is what the action bar sticks to. */
       .scan-form-card {
         overflow: visible;
       }
       .sticky-action-bar {
         position: sticky;
         bottom: 0;
         z-index: 5;
         background-color: #ffffff;
         border-top: 1px solid #ced4da;
       }
       /* Doubled id on purpose: bslib pins the panel with a rule of its own at
          `#shiny-notification-panel#shiny-notification-panel`, and a single id
          loses to it. Left unmatched, its `bottom` survived alongside our
          `top`, stretching the panel between the two — a 59px toast adrift in a
          438px box, sitting well above centre. */
       #shiny-notification-panel#shiny-notification-panel {
         top: 50%; left: 50%; right: auto; bottom: auto;
         transform: translate(-50%, -50%);
         width: auto; max-width: 34rem;
         height: auto;
       }
       #shiny-notification-panel .shiny-notification {
         font-size: 1.05rem;
         padding: 1rem 2.5rem 1rem 1.25rem;
         opacity: 1;
       }"
      )
    ),

  # ---- Setup: before scanning, where the camera goes and what Lumo gets ----
  # Stands alone and writes nothing: Scan fills itself from the .hdr after the
  # capture, and two sources for one field are how stale inputs creep in.
  bslib::nav_panel(
    title = "Setup",
    bslib::layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      bslib::card(
        class = "bslib-card-box-shadow-none",
        fill = FALSE,
        bslib::card_header(shiny::strong("Your rig")),
        bslib::card_body(
          shiny::radioButtons(
            "setup_lens",
            tip(
              "Lens",
              "Calibrated objectives only, from the package's lens file."
            ),
            choices = setup_lens_choices(LENSES),
            selected = character(0)
          ),
          shiny::div(
            class = "d-flex flex-wrap gap-3",
            shiny::numericInput(
              "setup_table_mm",
              tip(
                "Table (mm)",
                "The top of the table, measured from the bottom of the grey block, with the table moved to the sample's height."
              ),
              value = NA,
              width = LABELLED_FIELD_WIDTH
            ),
            shiny::numericInput(
              "setup_exposure_ms",
              tip(
                "Exposure (ms)",
                "The integration time you will set in Lumo."
              ),
              value = NA,
              min = 0,
              width = LABELLED_FIELD_WIDTH
            ),
            shiny::numericInput(
              "setup_fps_hz",
              tip(
                "Frame rate (Hz)",
                "Blank for the highest allowed, rounded down to a multiple of 5 where one fits."
              ),
              value = NA,
              min = 0,
              width = LABELLED_FIELD_WIDTH
            )
          ),
          shiny::div(
            shiny::actionLink(
              "setup_heights",
              "How to read the heights",
              icon = bsicons::bs_icon("rulers")
            )
          ),
          shiny::radioButtons(
            "setup_aim",
            tip(
              "Aim by",
              "Give one of the three; the other two follow. The holder is read at its bottom edge."
            ),
            choices = c(
              "FOV" = "fov",
              "Pixel size" = "pixel",
              "Holder" = "holder"
            ),
            inline = TRUE
          ),
          shiny::div(
            class = "d-flex flex-wrap gap-3",
            shiny::numericInput(
              "setup_aim_value",
              "FOV (mm)",
              value = NA,
              min = 0,
              width = LABELLED_FIELD_WIDTH
            ),
            shiny::numericInput(
              "setup_start_mm",
              tip("Start (mm)", "Motor position at scan start."),
              value = NA,
              width = LABELLED_FIELD_WIDTH
            ),
            shiny::numericInput(
              "setup_stop_mm",
              tip("Stop (mm)", "Motor position at scan stop."),
              value = NA,
              width = LABELLED_FIELD_WIDTH
            )
          )
        )
      ),
      bslib::card(
        class = "bslib-card-box-shadow-none",
        fill = FALSE,
        bslib::card_header(shiny::strong("Set on the rig and in Lumo")),
        bslib::card_body(shiny::uiOutput("setup_result"))
      )
    )
  ),

  bslib::nav_panel(
    title = "Scan",

    # ---- The cold state: reminders until a capture is loaded -------------
    # Pinned to its own height. A nav panel lays its children out as flex items,
    # and `fill = FALSE` sizes the *card* to its content without helping the
    # uiOutput wrapper around it — which stays a shrinkable item and collapses
    # the card to nothing. The card renders either way; it is simply zero pixels
    # tall, which is a long way from an obvious symptom.
    shiny::uiOutput("cold_reminders", style = "flex: 0 0 auto;"),

    # ---- Card 1: the scan and its geometry -------------------------------
    bslib::card(
      class = "bslib-card-box-shadow-none",
      # Sized to its content: as a fill item inside a fill page the card was
      # clipped to the viewport and scrolled internally, so the tab had a scroll
      # region inside a scroll region. Only the screening card fills.
      fill = FALSE,
      bslib::card_header(
        shiny::div(
          class = "d-flex gap-3 flex-wrap align-items-start",
          shiny::div(
            shinyFiles::shinyFilesButton(
              "scan_hdr",
              "Load scan .hdr",
              "Select the capture .hdr",
              multiple = FALSE,
              icon = bsicons::bs_icon("file-earmark-text")
            )
          ),
          shiny::div(
            class = "small",
            shiny::uiOutput("discovery")
          )
        )
      ),
      bslib::card_body(
        shiny::textInput(
          "name",
          tip("Name", "Capture name; autofills from the .hdr filename."),
          width = "100%"
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),

          # Left: what you set on the rig and what the scan came out as.
          shiny::div(
            bslib::layout_columns(
              col_widths = c(4, 4, 4),
              shiny::numericInput(
                "target_start_mm",
                tip("Start (mm)", "Motor position at scan start."),
                value = NA,
                width = NUMERIC_FIELD_WIDTH
              ),
              shiny::numericInput(
                "target_stop_mm",
                tip("Stop (mm)", "Motor position at scan stop."),
                value = NA,
                width = NUMERIC_FIELD_WIDTH
              ),
              shiny::numericInput(
                "fov_mm",
                tip("FOV (mm)", "Across-track field of view set in Lumo."),
                value = NA,
                min = 0,
                width = NUMERIC_FIELD_WIDTH
              ),
              shiny::numericInput(
                "nrow",
                tip("Lines (rows)", "Along-track. From the .hdr `lines`."),
                value = NA,
                min = 1,
                width = NUMERIC_FIELD_WIDTH
              ),
              shiny::numericInput(
                "ncol",
                tip("Samples (cols)", "Across-track. From the .hdr `samples`."),
                value = NA,
                min = 1,
                width = NUMERIC_FIELD_WIDTH
              ),
              shiny::numericInput(
                "nlyr",
                tip("Bands", "From the .hdr `bands`."),
                value = NA,
                min = 1,
                width = NUMERIC_FIELD_WIDTH
              )
            )
          ),

          # Right: everything the five numbers above imply. Nothing is typed
          # here — that is the point.
          shiny::div(
            # Derived values carry the one bit of colour on this card: the whole
            # point of the panel is that five numbers are typed and the rest is
            # computed, and in plain text the two were indistinguishable.
            bslib::layout_columns(
              col_widths = c(7, 5),
              shiny::div(
                shiny::div(
                  shiny::strong("Scan length: "),
                  shiny::span(
                    class = "text-primary fw-semibold",
                    shiny::textOutput("out_length", inline = TRUE)
                  )
                ),
                shiny::div(
                  shiny::strong("Est. scan time: "),
                  shiny::span(
                    class = "text-primary fw-semibold",
                    shiny::textOutput("out_scan_time", inline = TRUE)
                  )
                ),
                # Named for what it is rather than for the sidecar keys, which
                # read as jargon on screen — the keys stay in brackets because
                # that is what lands in the file. Two numbers, never averaged: a
                # single figure would describe no pixel in the raster and would
                # hide exactly the anisotropy this panel exists to expose.
                shiny::div(
                  class = "mt-2",
                  shiny::strong("Spatial resolution")
                ),
                shiny::div(
                  class = "ms-3",
                  shiny::strong("along-track (yres): "),
                  shiny::span(
                    class = "text-primary fw-semibold",
                    shiny::textOutput("out_yres", inline = TRUE)
                  )
                ),
                shiny::div(
                  class = "ms-3",
                  shiny::strong("across-track (xres): "),
                  shiny::span(
                    class = "text-primary fw-semibold",
                    shiny::textOutput("out_xres", inline = TRUE)
                  )
                ),
                shiny::div(
                  class = "mt-2",
                  shiny::strong("Ideal FOV for square pixels: "),
                  shiny::span(
                    class = "text-primary fw-semibold",
                    shiny::textOutput("out_ideal_fov", inline = TRUE)
                  )
                )
              ),
              shiny::uiOutput("out_ratio_box")
            )
          )
        )
      )
    ),

    # ---- Card 2: the rest of the sidecar ---------------------------------
    bslib::card(
      class = c("bslib-card-box-shadow-none", "scan-form-card"),
      # Sized to its content: as a fill item inside a fill page the card was
      # clipped to the viewport and scrolled internally, so the tab had a scroll
      # region inside a scroll region. Only the screening card fills.
      fill = FALSE,
      bslib::card_body(
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
          shiny::div(
            field_group(
              "Session",
              "collection",
              shiny::div(
                class = "d-flex flex-wrap gap-3",
                shiny::textInput(
                  "session_id",
                  tip(
                    "Session ID",
                    "Groups scans sharing one white reference."
                  ),
                  width = TEXT_FIELD_WIDTH
                ),
                shiny::textInput(
                  "operator",
                  tip("Operator", "Who ran the scan."),
                  width = TEXT_FIELD_WIDTH
                ),
                shiny::textInput(
                  "campaign_prefix",
                  tip(
                    "Campaign prefix",
                    "The PREFIX in PREFIX_CC-SS_TIMESTAMP."
                  ),
                  width = TEXT_FIELD_WIDTH
                ),
                shiny::textInput(
                  "dataset_name",
                  tip("Dataset name", "The dataset this capture belongs to."),
                  width = TEXT_FIELD_WIDTH
                )
              )
            ),
            field_group(
              "Instrument",
              "camera",
              shiny::div(
                class = "d-flex flex-wrap gap-3 align-items-start",
                shiny::radioButtons(
                  "sensor_type",
                  tip(
                    "Sensor type",
                    "The spectral range, not the camera model. Closed on purpose: a new camera of any make is still one of these two."
                  ),
                  choices = names(LENS_BY_SENSOR),
                  selected = character(0),
                  inline = TRUE
                ),
                shiny::textInput(
                  "manufacturer",
                  tip(
                    "Manufacturer",
                    "Defaults to Specim, the rig this app targets."
                  ),
                  value = "Specim",
                  width = TEXT_FIELD_WIDTH
                ),
                shiny::div(
                  shiny::radioButtons(
                    "lens",
                    tip(
                      "Lens",
                      "The objectives available for the selected sensor. Pick the sensor first — switching it clears an objective that does not belong to the new one."
                    ),
                    choices = LENS_OTHER,
                    selected = character(0),
                    inline = TRUE
                  ),
                  # Client-side, so the field appears the instant "Other" is picked.
                  shiny::conditionalPanel(
                    condition = sprintf("input.lens == '%s'", LENS_OTHER),
                    shiny::textInput(
                      "lens_other",
                      label = NULL,
                      placeholder = "Objective name"
                    )
                  ),
                  # Provenance for the field above rather than a field of its own:
                  # the pack is where the objective was read from, it is never
                  # typed, and only its file name is kept — the directory is a
                  # fact about one rig's disk, not about the capture.
                  shiny::div(
                    class = "small text-muted",
                    shiny::textOutput("cal_pack_note", inline = TRUE)
                  )
                )
              )
            )
          ),
          shiny::div(
            field_group(
              "Acquisition",
              "grid-3x3",
              shiny::div(
                class = "d-flex flex-wrap gap-3",
                shiny::numericInput(
                  "et_target_ms",
                  tip("ET target (ms)", "From the capture .hdr `tint`."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "et_white_ms",
                  tip("ET white (ms)", "From the WHITEREF .hdr `tint`."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "frame_rate_hz",
                  tip("Frame rate (Hz)", "From the .hdr `fps`."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "scanning_speed_mm_s",
                  tip("Scanning speed (mm/s)", "As set in Lumo."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "spectral_binning",
                  tip("Spectral binning", "From the .hdr binning."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "spatial_binning",
                  tip("Spatial binning", "From the .hdr binning."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "spectral_resolution_nm",
                  tip("Spectral resolution (nm)", "Calibrated value or blank."),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "camera_position_mm",
                  tip(
                    "Camera position (mm)",
                    "Enables future focus-signature QC."
                  ),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "stage_position_mm",
                  tip(
                    "Stage position (mm)",
                    "Enables future focus-signature QC."
                  ),
                  value = NA,
                  width = LABELLED_FIELD_WIDTH
                )
              ),
              shiny::div(
                class = "small",
                shiny::strong("Spectral axes: "),
                shiny::textOutput("spectral_chip", inline = TRUE)
              )
            ),
            field_group(
              "QC",
              "clipboard-check",
              shiny::div(
                class = "d-flex flex-wrap gap-3",
                shiny::numericInput(
                  "dropped_frames",
                  tip("Dropped frames", "From the .log. Zero is valid."),
                  value = NA,
                  min = 0,
                  width = LABELLED_FIELD_WIDTH
                ),
                shiny::numericInput(
                  "gcp_count",
                  tip(
                    "GCP count",
                    "Number of ground-control pins. Zero is valid."
                  ),
                  value = NA,
                  min = 0,
                  width = LABELLED_FIELD_WIDTH
                )
              )
            )
          )
        )
      ),
      # Pinned: the form is a little over one screen on a rig monitor, and the
      # commit action should never be the thing you have to go looking for.
      bslib::card_footer(
        class = "sticky-action-bar",
        shiny::div(
          class = "d-flex align-items-center gap-2 flex-wrap",
          shinyFiles::shinyDirButton(
            "save_dir_btn",
            "Folder\u2026",
            "Select save folder",
            icon = bsicons::bs_icon("folder")
          ),
          shiny::span(
            shiny::strong("Save to: "),
            shiny::textOutput("save_target", inline = TRUE)
          ),
          # checkboxInput's root is its .shiny-input-container, which carries a
          # bottom margin; mb-0 on that root drops it so the box sits on the
          # row's centre line with the buttons instead of nudging the row taller.
          htmltools::tagAppendAttributes(
            shiny::checkboxInput("overwrite", "Overwrite", value = FALSE),
            class = "mb-0"
          ),
          # ms-auto pushes the actions to the far right; the left cluster keeps
          # its natural width. flex-wrap drops them to a second line only when
          # the card is too narrow to hold everything.
          shiny::div(
            class = "d-flex gap-2 ms-auto",
            shiny::actionButton(
              "save",
              "Save sidecar",
              icon = bsicons::bs_icon("save"),
              class = "btn-primary"
            ),
            shiny::actionButton(
              "clear_session",
              "Clear session",
              icon = bsicons::bs_icon("eraser"),
              # Filled, not outlined: the other buttons on this bar are outlined
              # pickers, so an outlined Clear read as one more of them and the
              # only thing marking it destructive was a border colour. Solid is
              # the divide — filled means the button changes something.
              class = "btn-danger"
            )
          )
        )
      )
    )
  ),

  # ---- Ruler: pixel size measured from the rulers in the image -------------
  # Works on the capture loaded on Scan. Results stay here until "Use on Scan"
  # hands them over.
  bslib::nav_panel(
    title = "Ruler",
    bslib::card(
      class = "bslib-card-box-shadow-none",
      # Same viewport-relative height as the Saturation card, for the same
      # reason.
      height = "calc(100vh - 7rem)",
      bslib::card_header(
        shiny::div(
          class = "d-flex gap-4 flex-wrap align-items-center",
          shiny::div(
            class = "small",
            shiny::strong("Measuring: "),
            shiny::textOutput("rul_source_label", inline = TRUE)
          ),
          shiny::div(
            class = "mb-n3",
            shiny::radioButtons(
              "rul_ruler",
              NULL,
              choices = c("Across" = "across", "Along" = "along"),
              inline = TRUE
            )
          ),
          shiny::div(
            class = "mb-n3 d-flex gap-2",
            shiny::span(class = "small", "Zoom"),
            shiny::radioButtons(
              "rul_zoom",
              NULL,
              choices = c("1\u00d7" = "1", "2\u00d7" = "2", "4\u00d7" = "4"),
              selected = "2",
              inline = TRUE
            )
          )
        )
      ),
      bslib::card_body(
        shiny::div(
          class = "d-flex gap-3 h-100",
          shiny::div(
            class = "h-100 flex-shrink-0",
            style = "width: 150px;",
            shiny::plotOutput(
              "rul_strip",
              height = "100%",
              click = "rul_strip_click"
            )
          ),
          shiny::div(
            class = "h-100 flex-grow-1",
            # Without a minimum of zero a flex child refuses to shrink below the
            # plot it already holds, so narrowing the window would push the
            # results off the card.
            style = "min-width: 0; cursor: crosshair;",
            shiny::plotOutput(
              "rul_view",
              height = "100%",
              click = "rul_view_click"
            )
          ),
          shiny::div(
            class = "h-100 flex-shrink-0 overflow-auto",
            style = "width: 330px;",
            shiny::div(
              class = "small text-muted mb-3",
              "Click the strip on the left to move the view. Click a tick in",
              "the view, type its value in mm (a printed 3 cm is 30) and press",
              "Enter."
            ),
            shiny::div(class = "small mb-1", shiny::textOutput("rul_pending")),
            shiny::div(
              class = "d-flex gap-2 align-items-end mb-3",
              shiny::numericInput(
                "rul_mm",
                "Value (mm)",
                value = NA,
                width = NUMERIC_FIELD_WIDTH
              ) |>
                shiny::tagAppendAttributes(class = "mb-0"),
              shiny::actionButton(
                "rul_add",
                "Add mark",
                class = "btn-outline-primary"
              )
            ),
            shiny::uiOutput("rul_result"),
            shiny::div(
              class = "border-bottom small mb-2",
              shiny::strong("Keep the marks")
            ),
            shiny::div(
              class = "d-flex gap-2 align-items-end mb-1",
              shiny::textInput(
                "rul_clicked_by",
                "Clicked by",
                width = NUMERIC_FIELD_WIDTH
              ) |>
                shiny::tagAppendAttributes(class = "mb-0"),
              shiny::actionButton(
                "rul_save",
                "Add to marks.csv",
                class = "btn-outline-primary text-nowrap px-3"
              )
            ),
            shiny::div(
              class = "small text-muted text-break",
              shiny::textOutput("rul_csv")
            )
          )
        ),
        # A long ruler is twenty-odd marks, so each one is click, type, Enter:
        # the field takes the focus on a click in the view, and Enter adds the
        # mark. `change` first, because Shiny holds typed digits back for a
        # moment and the button would otherwise read the field as still blank.
        shiny::tags$script(shiny::HTML(
          "$(document).on('click', '#rul_view', () => $('#rul_mm').trigger('focus'));
           $(document).on('keydown', '#rul_mm', (e) => {
             if (e.key !== 'Enter') return;
             e.preventDefault();
             $('#rul_mm').trigger('change');
             $('#rul_add').trigger('click');
           });"
        ))
      )
    )
  ),

  bslib::nav_panel(
    title = "Review",
    bslib::card(
      class = "bslib-card-box-shadow-none",
      # Sized to its content: as a fill item inside a fill page the card was
      # clipped to the viewport and scrolled internally, so the tab had a scroll
      # region inside a scroll region. Only the screening card fills.
      fill = FALSE,
      bslib::card_header(
        shiny::div(
          class = "d-flex gap-3 flex-wrap align-items-center",
          shinyFiles::shinyFilesButton(
            "review_yaml",
            "Load sidecar",
            "Select a .yaml sidecar",
            multiple = FALSE,
            icon = bsicons::bs_icon("file-earmark-text")
          ),
          shiny::span(
            class = "small",
            shiny::strong("Editing: "),
            shiny::textOutput("review_path_label", inline = TRUE)
          )
        )
      ),
      bslib::card_body(
        shiny::uiOutput("review_editor")
      ),
      bslib::card_footer(
        # Nothing to save until a sidecar is read, so the button starts dead and
        # the load observer wakes it.
        shiny::actionButton(
          "review_save",
          "Save changes",
          icon = bsicons::bs_icon("save"),
          class = "btn-primary",
          disabled = TRUE
        )
      )
    )
  ),

  bslib::nav_panel(
    title = "Saturation",
    bslib::card(
      class = "bslib-card-box-shadow-none",
      # A viewport-relative height instead of page fill: naming a panel
      # `fillable` makes the whole page a fixed-height flex container, and the
      # form panels then overflowed it with nothing to scroll — on a 900px
      # window Save sat at y=996 and could not be reached at all. Only this
      # card needs the window, so only this card asks for it.
      height = "calc(100vh - 7rem)",
      bslib::card_header(
        shiny::div(
          class = "d-flex gap-3 flex-wrap align-items-center",
          shiny::div(
            class = "small",
            shiny::strong("Screening: "),
            shiny::textOutput("sat_source_label", inline = TRUE)
          )
        )
      ),
      bslib::card_body(
        # The preview is the only element that grows with the window; the note
        # and the verdict keep their natural height.
        class = "d-flex flex-column",
        shiny::div(
          class = "small text-muted mb-2 flex-shrink-0",
          "Raw digital numbers, no references. Drag on the preview to screen a",
          "region of interest and keep the tape and tray out of the count;",
          "click it to screen the full frame. The preview is",
          "decimated and its aspect ratio is deliberately broken — axes are",
          "line and sample indices. After a screen, overexposed pixels are",
          "washed over the preview in red, darker where more of the area clips:",
          "clipping on the specimen means recapture, clipping confined to the",
          "tray or a column of hot pixels means screen a tighter region instead."
        ),
        shiny::div(
          class = "flex-grow-1",
          style = "min-height: 240px;",
          shiny::plotOutput(
            "sat_preview_plot",
            height = "100%",
            # The brush outlives a redraw, because finishing a screen redraws the
            # plot to wash the map over it and resetting here would take the
            # region of interest away at the moment its result appears. A brush
            # is only ever stale across captures, and the load observer clears it
            # there by hand.
            brush = shiny::brushOpts(id = "sat_brush", resetOnNew = FALSE)
          )
        ),
        # The verdict's slot is reserved whether or not there is a verdict in it:
        # letting it appear would resize the plot, and a redrawn plot drops the
        # brush the reader just made.
        shiny::div(
          class = "flex-shrink-0 overflow-auto",
          style = "height: 76px;",
          shiny::uiOutput("sat_report")
        )
      ),
      bslib::card_footer(
        shiny::div(
          class = "d-flex gap-3 flex-wrap align-items-end",
          # Radios rather than dropdowns: the card fills the window, so its
          # controls sit against the bottom edge and a dropdown would open into
          # it. Both lists are short enough to show whole.
          shiny::div(
            shiny::radioButtons(
              "sat_composite",
              tip(
                "Preview composite",
                "Which three raw bands to draw. Display only — it has no bearing on which bands are screened."
              ),
              choices = names(PREVIEW_COMPOSITES),
              selected = "RGB",
              inline = TRUE
            )
          ),
          shiny::div(
            shiny::radioButtons(
              "sat_band_step",
              tip(
                "Screen every Nth band",
                "Reading fewer bands is proportionally faster and can only undercount: clipping runs across dozens of neighbouring bands, so a sampled screen still finds nearly every affected pixel, and every pixel it does find is genuinely saturated."
              ),
              choices = BAND_STEPS,
              selected = "1",
              inline = TRUE
            )
          ),
          shiny::div(
            shiny::numericInput(
              "sat_percent",
              tip(
                "Limit (% of full scale)",
                "A pixel counts as overexposed at or above this share of the 16-bit ceiling. Response compresses before it clips, so the limit sits below 100%."
              ),
              value = 97.5,
              min = 50,
              max = 100,
              step = 0.5,
              width = "180px"
            )
          ),
          shiny::div(
            class = "small text-muted pb-3",
            shiny::textOutput("sat_limit_label", inline = TRUE)
          ),
          shiny::div(
            class = "pb-3",
            shiny::actionButton(
              "sat_run",
              "Screen for saturation",
              icon = bsicons::bs_icon("eyedropper"),
              class = "btn-primary"
            )
          )
        )
      )
    )
  ),

  bslib::nav_panel(
    title = "Inventory",
    bslib::card(
      class = "bslib-card-box-shadow-none",
      fill = FALSE,
      bslib::card_header(
        shiny::div(
          class = "d-flex gap-3 flex-wrap align-items-center",
          # Outlined: both of these pick something rather than change something,
          # which is the rule the Scan panel's Load and Folder buttons follow.
          shinyFiles::shinyDirButton(
            "inv_dir",
            "Choose campaign folder",
            "Select a folder to inventory",
            icon = bsicons::bs_icon("folder2-open"),
            class = "btn-outline-primary"
          ),
          shiny::actionButton(
            "inv_refresh",
            "Re-read",
            icon = bsicons::bs_icon("arrow-clockwise"),
            class = "btn-outline-primary"
          ),
          shiny::div(class = "small", shiny::uiOutput("inv_summary"))
        )
      ),
      bslib::card_body(
        shiny::div(
          class = "small text-muted mb-3",
          "Every capture under the chosen folder, oldest first, with what the",
          "folder holds and whether a sidecar has been written for it. Headers",
          "and file names only — no capture is opened, so this is safe to run",
          "while a scan is in progress. Choose a campaign or a core, not a whole",
          "drive.",
          shiny::br(),
          "Load puts a capture on the Scan panel exactly as picking its .hdr",
          "would, which is the short way back to a scan you already logged."
        ),
        shiny::div(class = "table-responsive", shiny::uiOutput("inv_table"))
      )
    )
  )
)

# ==========================================================================
# Server
# ==========================================================================

server <- function(input, output, session) {
  volumes <- shinyFiles::getVolumes()()

  # The single place the lens radio is rewritten, so a sensor change and a scan
  # load cannot fight over it. `keep_mismatch` says what to do with an objective
  # that does not belong to `sensor`: an operator switching camera means the old
  # objective is simply wrong and goes, while a calibration pack naming one means
  # something is off with the capture and the value has to be seen, not dropped.
  refresh_lens <- function(sensor, desired, keep_mismatch = FALSE) {
    valid <- lens_choices(sensor)
    desired <- nz(desired)

    if (is.null(desired) || desired %in% valid) {
      shiny::updateRadioButtons(
        session,
        "lens",
        choices = valid,
        selected = desired %||% character(0),
        inline = TRUE
      )
      return(invisible(NULL))
    }

    shiny::updateRadioButtons(
      session,
      "lens",
      choices = valid,
      selected = if (keep_mismatch) LENS_OTHER else character(0),
      inline = TRUE
    )

    if (keep_mismatch) {
      shiny::updateTextInput(session, "lens_other", value = desired)
      shiny::showNotification(
        # With no sensor there is nothing to contradict, only nothing to check
        # the objective against.
        if (is.null(nz(sensor))) {
          paste0(
            "No sensor to check ",
            desired,
            " against. Kept under Other — select the sensor."
          )
        } else {
          paste0(
            desired,
            " is not a ",
            sensor,
            " objective. Kept under Other — check the capture."
          )
        },
        type = "warning",
        duration = NULL
      )
    } else {
      shiny::updateTextInput(session, "lens_other", value = "")
      shiny::showNotification(
        paste0(desired, " is not a ", sensor, " objective. Lens cleared."),
        type = "warning"
      )
    }
  }

  # Switching sensor re-offers that sensor's objectives and drops one that does
  # not belong to it.
  shiny::observeEvent(
    input$sensor_type,
    refresh_lens(input$sensor_type, input$lens, keep_mismatch = FALSE),
    ignoreInit = TRUE
  )

  # Autofilled spectral axes (never form fields): set on capture .hdr load,
  # feeds the chip and the save call.
  spectral <- shiny::reactiveVal(NULL)

  # Read from the header, shown under the lens, never typed — so it is held here
  # rather than in an input.
  cal_pack <- shiny::reactiveVal(NULL)

  # What the last capture .hdr pick turned up in its folder.
  found <- shiny::reactiveVal(NULL)

  # What the capture's .log said about frames. Held rather than re-read, so the
  # dropped-frame verdict and the form field come from one parse of one file.
  frames <- shiny::reactiveVal(NULL)

  # Default sidecar folder: the scan root (parent of the capture/ folder that
  # holds the .hdr), overridable via the Folder… button.
  save_dir <- shiny::reactiveVal(NULL)

  # Sidecar loaded into the Review panel: the hsi_metadata object and the path
  # it came from. The object is edited in place and written back to the path.
  review_md <- shiny::reactiveVal(NULL)
  review_path <- shiny::reactiveVal(NULL)

  shinyFiles::shinyFileChoose(
    input,
    "scan_hdr",
    roots = volumes,
    filetypes = "hdr"
  )
  shinyFiles::shinyDirChoose(input, "save_dir_btn", roots = volumes)
  shinyFiles::shinyFileChoose(
    input,
    "review_yaml",
    roots = volumes,
    filetypes = c("yaml", "yml")
  )
  shinyFiles::shinyDirChoose(input, "inv_dir", roots = volumes)

  # ---- The scan --------------------------------------------------------
  # Five numbers in, four out. Each derived value is computed independently, so
  # a half-filled form shows what it can instead of blanking the whole readout:
  # you get the ideal FOV from a test scan before any FOV has been set, and the
  # aspect ratio the moment one has.
  geom <- shiny::reactive({
    start <- nz(input$target_start_mm)
    stop <- nz(input$target_stop_mm)
    fov <- nz(input$fov_mm)
    lines <- nz(input$nrow)
    samples <- nz(input$ncol)
    speed <- nz(input$scanning_speed_mm_s)

    length_mm <- if (!is.null(start) && !is.null(stop) && stop > start) {
      stop - start
    } else {
      NA_real_
    }

    # Measured on the Ruler page, and only for a scan whose positions were never
    # logged: one typed position is enough to rule it out.
    ruler_yres <- if (is.null(start) && is.null(stop)) rul_used()[["yres"]]

    # Along-track traverse time: how long the stage takes to cover the scan at
    # the set speed. A pre-scan sanity check, and a post-hoc read of duration.
    scan_time_s <- if (!is.na(length_mm) && !is.null(speed) && speed > 0) {
      length_mm / speed
    } else {
      NA_real_
    }

    # Along-track: fixed by the motors and the frame rate. FOV cannot change it.
    # Always length / nrow, dropped frames or not, so the sidecar's yres means one
    # thing on every capture. A capture that dropped frames is rescanned (lab
    # rule, 2026-09-24); the discovery list says what the drop did to the
    # geometry, as information only, and processing corrects archive scans from
    # the log.
    yres <- if (!is.na(length_mm) && !is.null(lines) && lines > 0) {
      length_mm * 1000 / lines
    } else {
      ruler_yres %||% NA_real_
    }

    # Across-track: the optics. This is the only knob that squares the pixels.
    xres <- if (!is.null(fov) && !is.null(samples) && fov > 0 && samples > 0) {
      fov * 1000 / samples
    } else {
      NA_real_
    }

    list(
      length_mm = length_mm,
      yres = yres,
      yres_from_ruler = !is.null(ruler_yres),
      xres = xres,
      xres_from_ruler = fov_from_ruler(),
      aspect_ratio = yres / xres,
      ideal_fov_mm = if (!is.na(yres) && !is.null(samples)) {
        yres * samples / 1000
      } else {
        NA_real_
      },
      scan_time_s = scan_time_s
    )
  })

  fmt_num <- function(v, digits, unit) {
    if (is.na(v)) "\u2014" else paste(round(v, digits), unit)
  }

  # Duration as "45 s" or "3 min 07 s".
  fmt_time <- function(s) {
    if (is.na(s)) {
      return("\u2014")
    }
    s <- round(s)
    if (s < 60) {
      return(paste0(s, " s"))
    }
    sprintf("%d min %02d s", s %/% 60, s %% 60)
  }

  output$out_length <- shiny::renderText(
    fmt_num(geom()$length_mm, 2, "mm")
  )
  output$out_yres <- shiny::renderText(
    fmt_num(
      geom()$yres,
      2,
      if (geom()$yres_from_ruler) "\u00b5m/px (ruler)" else "\u00b5m/px"
    )
  )
  output$out_xres <- shiny::renderText(
    fmt_num(
      geom()$xres,
      2,
      if (geom()$xres_from_ruler) "\u00b5m/px (ruler)" else "\u00b5m/px"
    )
  )
  output$out_ideal_fov <- shiny::renderText(
    fmt_num(geom()$ideal_fov_mm, 3, "mm")
  )
  output$out_scan_time <- shiny::renderText(
    fmt_time(geom()$scan_time_s)
  )

  output$out_ratio_box <- shiny::renderUI({
    ratio <- geom()$aspect_ratio
    tier <- ratio_tier(ratio)
    # Capped to the height of the two rows of fields beside it. Left uncapped the
    # box stretches to the grid row and, being the tallest thing in it, sets the
    # row height itself \u2014 241px against 149px of fields, which is the overhang.
    # `fill = FALSE` does not help: the stretch comes from the grid, not the box.
    bslib::value_box(
      title = "Aspect ratio",
      value = if (is.na(ratio)) "\u2014" else round(ratio, 3),
      shiny::p(tier$label),
      showcase = bsicons::bs_icon(tier$icon),
      showcase_layout = "top right",
      theme = tier$theme,
      max_height = "150px"
    )
  })

  # ---- Setup -------------------------------------------------------------
  # One number field whose meaning follows the aim. Its value is cleared on a
  # switch: 200 as an FOV in mm is nonsense as a pixel size in µm.
  shiny::observeEvent(
    input$setup_aim,
    {
      shiny::updateNumericInput(
        session,
        "setup_aim_value",
        label = c(
          fov = "FOV (mm)",
          pixel = "Pixel size (\u00b5m)",
          holder = "Holder (mm)"
        )[[input$setup_aim]],
        value = NA
      )
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$setup_heights,
    shiny::showModal(heights_dialog())
  )

  setup <- shiny::reactive({
    i <- nz(input$setup_lens)
    if (is.null(i) || is.null(LENSES)) {
      return(NULL)
    }
    setup_plan(
      lens = LENSES[as.integer(i), ],
      table_mm = nz(input$setup_table_mm),
      aim = input$setup_aim,
      value = nz(input$setup_aim_value),
      exposure_ms = nz(input$setup_exposure_ms),
      fps = nz(input$setup_fps_hz),
      start_mm = nz(input$setup_start_mm),
      stop_mm = nz(input$setup_stop_mm)
    )
  })

  output$setup_result <- shiny::renderUI({
    if (is.null(LENSES)) {
      return(shiny::div(
        class = "alert alert-danger mb-0",
        "No lens file found: reinstall hsical."
      ))
    }
    p <- setup()
    if (is.null(p)) {
      return(shiny::p(
        class = "text-muted mb-0",
        "Pick a lens, then fill in the table, exposure and what you aim for."
      ))
    }

    readout <- \(label, value) {
      shiny::div(
        shiny::div(class = "small text-muted", label),
        shiny::div(class = "fs-3 fw-semibold", value)
      )
    }
    line <- \(label, value) {
      shiny::div(
        class = "d-flex justify-content-between border-top py-1",
        shiny::span(label),
        shiny::strong(value)
      )
    }
    alerts <- purrr::map(
      p$warnings,
      \(w) {
        shiny::div(
          class = paste0("alert alert-", w$level, " mt-2 mb-0 py-2"),
          w$text
        )
      }
    )

    # Holder and FOV only: no FOV, nothing else to work out.
    if (is.null(p$fps_hz)) {
      return(shiny::tagList(
        shiny::div(
          class = "d-flex flex-wrap gap-4 mb-2",
          readout("Holder", paste(p$holder_mm, "mm"))
        ),
        alerts
      ))
    }

    shiny::tagList(
      shiny::div(
        class = "d-flex flex-wrap gap-4 mb-2",
        readout("Holder", paste(p$holder_mm, "mm")),
        readout("FOV for Lumo", sprintf("%.1f mm", p$fov_mm)),
        readout(
          if (p$fps_auto) "Frame rate (auto)" else "Frame rate",
          paste(format(p$fps_hz), "Hz")
        )
      ),
      line("Pixel size", fmt_num(p$pixel_um, 1, "\u00b5m")),
      line(
        "Frame-rate window",
        sprintf("%.1f to %.1f Hz", p$fps_lo, p$fps_hi)
      ),
      line("Max exposure at this rate", fmt_num(p$et_max_rate_ms, 2, "ms")),
      line(
        "Max exposure for square pixels",
        fmt_num(p$et_max_square_ms, 0, "ms")
      ),
      line("Tray speed", fmt_num(p$speed_mm_s, 2, "mm/s")),
      line("Scan time", fmt_time(p$time_s)),
      alerts,
      # Last, so a warning stays next to the numbers it is about.
      if (!is.null(tray <- tray_view(p$fov_mm))) tray_picture(tray)
    )
  })

  # ---- Load a scan: one pick, whole capture folder ----------------------
  # A function rather than the body of the file-dialog observer, because the
  # Inventory panel loads a capture too and there must be exactly one way a
  # capture reaches the form.
  load_capture <- function(path) {
    hdr <- parse_hdr(path)
    if (is.null(hdr)) {
      return()
    }

    cap <- discover_capture(path)
    found(cap)
    save_dir(cap$scan_root)

    shiny::updateTextInput(
      session,
      "name",
      value = tools::file_path_sans_ext(basename(path))
    )
    if (!is.na(hdr[["camera"]])) {
      shiny::updateRadioButtons(
        session,
        "sensor_type",
        selected = hdr[["camera"]],
        inline = TRUE
      )
    }
    cal_pack(nz(hdr[["calibration_pack"]]))
    # The header's sensor governs which objectives are on offer, so the lens is
    # applied against the camera this capture actually names rather than against
    # whatever was selected before. An objective the pack names that contradicts
    # that sensor is surfaced under Other, never quietly dropped.
    sensor <- if (is.na(hdr[["camera"]])) {
      input$sensor_type
    } else {
      hdr[["camera"]]
    }

    refresh_lens(sensor, hdr[["lens"]], keep_mismatch = TRUE)

    # Every field below describes this capture's raster, so each follows the
    # header in both directions: a value present is written, a value absent is
    # cleared. Writing only when present left the previous capture's number in
    # place whenever a header lacked one — a Lumo header never does, but any
    # other vendor's or a hand-edited one can — and the next save recorded the
    # other scan's value without a word. Loading a capture means describing it.
    set_num <- \(id, value) {
      shiny::updateNumericInput(
        session,
        id,
        value = if (is.null(value) || is.na(value)) NA else value
      )
    }

    set_num("nrow", hdr[["lines"]])
    set_num("ncol", hdr[["samples"]])
    set_num("nlyr", hdr[["bands"]])
    set_num("et_target_ms", round(hdr[["tint"]], 3))
    set_num("frame_rate_hz", hdr[["fps"]])
    set_num("spectral_binning", hdr[["spectral_binning"]])
    set_num("spatial_binning", hdr[["spatial_binning"]])

    spectral(list(wavelengths = hdr[["wavelengths"]], fwhm = hdr[["fwhm"]]))

    # White reference: only its integration time matters to the sidecar, and it
    # is this capture's — so no WHITEREF sibling, or one without a tint, clears
    # the field rather than keeping the last capture's.
    white <- if (is.null(cap$white)) NULL else parse_hdr(cap$white)
    set_num(
      "et_white_ms",
      if (is.null(white)) NA else round(white[["tint"]], 3)
    )

    lg <- if (is.null(cap$log)) NULL else parse_log(cap$log)
    # The clock verdict travels with the log reading, since both describe the
    # same drops and are read together by the geometry and the discovery list.
    frames(if (is.null(lg)) NULL else c(lg, list(clock = clock_gap(hdr, lg))))

    # The field follows the log, including when there is no log to follow. The
    # count is only written under the condition that produced it, so leaving the
    # previous capture's number sitting in the field is how a sidecar ends up
    # recording another scan's dropped frames — the quiet failure
    # discover_capture()'s log search exists to avoid.
    shiny::updateNumericInput(
      session,
      "dropped_frames",
      value = if (is.null(lg) || is.na(lg[["dropped"]])) NA else lg[["dropped"]]
    )

    # Interrupts only when there is something to interrupt for. A dropped frame
    # is a line the stage moved past without the sensor recording it, so the
    # along-track geometry is locally wrong — and the moment worth knowing that
    # is this one, while the core is still on the stage, rather than later on
    # the way past the QC group. The discovery list keeps the same verdict where
    # it can be re-read; this is the part that arrives whether or not anyone was
    # looking at that corner of the screen.
    #
    # One id, so loading the next capture replaces this verdict instead of
    # stacking beside it. A notification that outlives the capture it describes
    # is worse than none.
    if (!is.null(lg) && !is.na(lg[["dropped"]]) && lg[["dropped"]] > 0) {
      shiny::showNotification(
        paste0(
          fmt_count(lg[["dropped"]]),
          if (lg[["dropped"]] == 1) " dropped frame" else " dropped frames",
          " in this capture — see the .log line above the form."
        ),
        id = "dropped_frames_note",
        type = "error",
        duration = NULL
      )
    } else {
      shiny::removeNotification("dropped_frames_note")
    }

    invisible(TRUE)
  }

  shiny::observeEvent(input$scan_hdr, {
    fi <- shinyFiles::parseFilePaths(volumes, input$scan_hdr)
    if (nrow(fi) == 0) {
      return()
    }
    load_capture(fi$datapath[[1]])
  })

  # The reminders, and only while there is nothing else to look at. Loading a
  # capture is what clears them, so they cost a returning operator one glance
  # and a new one the thirty seconds it takes to read them.
  output$cold_reminders <- shiny::renderUI({
    if (!is.null(found())) {
      return(NULL)
    }

    group <- function(g) {
      shiny::div(
        class = "col-md-4",
        shiny::div(class = "fw-bold mb-1", g[["when"]]),
        shiny::tags$ul(
          class = "mb-0 ps-3",
          purrr::map(g[["items"]], \(i) shiny::tags$li(class = "mb-1", i))
        )
      )
    }

    # Plain Bootstrap markup rather than bslib::card() and layout_columns().
    # A card built inside renderUI() does not pick up the fill bookkeeping that
    # the same call performs in the static UI: it came out with flex-shrink 1
    # against the other cards' 0, and the grid inside it collapsed with it, so
    # the whole thing rendered four thousand characters of HTML two pixels tall.
    # These classes are Bootstrap's own, which the theme already styles and
    # which carry no fill roles to go wrong.
    shiny::div(
      class = "card mb-3",
      shiny::div(
        class = "card-header d-flex gap-2 align-items-center",
        bsicons::bs_icon("clipboard-check"),
        shiny::strong("Before you start")
      ),
      shiny::div(
        class = "card-body",
        shiny::div(
          class = "small text-muted mb-3",
          "The things no header records and nothing here can check for you.",
          "This goes away when you load a capture."
        ),
        shiny::div(class = "row", purrr::map(COLD_REMINDERS, group))
      )
    )
  })

  # What the folder gave us. DARKREF is shown but never read: a matched dark at
  # the specimen's integration time is a protocol invariant, so its absence is
  # the thing worth seeing.
  output$discovery <- shiny::renderUI({
    cap <- found()
    if (is.null(cap)) {
      return(shiny::span(class = "text-muted", "No scan loaded."))
    }
    row <- function(label, path) {
      if (is.null(path)) {
        shiny::div(
          class = "text-danger",
          bsicons::bs_icon("x-lg"),
          " ",
          label,
          " not found"
        )
      } else {
        shiny::div(
          class = "text-success",
          bsicons::bs_icon("check-lg"),
          " ",
          shiny::span(class = "text-body", basename(path))
        )
      }
    }
    # The .log's frame count as a verdict rather than as a number waiting in a
    # form field. Nothing is shown when there is no log to read it from — the
    # row above already says why.
    #
    # Two states and no tiers. Any dropped frame is a real defect, and where the
    # line falls between a blemish and a recapture depends on what the scan is
    # for; the count and the share are both given so that call stays with the
    # operator. A threshold invented here would only have hidden it.
    dropped_row <- function(lg) {
      if (is.null(lg) || is.na(lg[["dropped"]])) {
        return(NULL)
      }

      n <- lg[["dropped"]]
      recorded <- lg[["recorded"]]

      if (n == 0) {
        return(shiny::div(
          class = "text-success mt-1",
          bsicons::bs_icon("check-lg"),
          " no dropped frames",
          if (!is.na(recorded)) {
            shiny::span(
              class = "text-body",
              paste(" in", fmt_count(recorded), "recorded")
            )
          }
        ))
      }

      shiny::tagList(
        shiny::div(
          class = "text-danger fw-bold mt-1",
          bsicons::bs_icon("exclamation-triangle"),
          " ",
          paste(
            fmt_count(n),
            if (n == 1) "dropped frame" else "dropped frames"
          ),
          if (!is.na(recorded) && recorded > 0) {
            sprintf(
              " of %s recorded (%.2f%%)",
              fmt_count(recorded),
              100 * n / recorded
            )
          }
        ),
        gap_note(lg)
      )
    }

    # What the drop did to the geometry, from the capture's own clock. Where the
    # stage provably kept moving, the pixel size is already corrected and what is
    # left to say is where the gaps sit — everything below one lies deeper than
    # its line index. Where the clock cannot tell, both pixel sizes are given and
    # nothing is corrected.
    gap_note <- function(lg) {
      clock <- lg[["clock"]]
      if (is.null(clock)) {
        return(NULL)
      }
      n <- lg[["dropped"]]
      recorded <- lg[["recorded"]]
      g <- geom()
      um <- \(v) if (is.na(v)) "—" else sprintf("%.2f µm", v)
      inc <- lg[["incidents"]]
      # The pixel size a moving stage gives: what the gaps are measured in,
      # whether the movement is proven or only a possibility.
      yres_moved <- g$yres * recorded / (recorded + n)

      # certain = FALSE when the clock cannot tell. The gaps are then only what
      # a moving stage would have left, so they are worded as a condition —
      # if the stage waited, nothing is missing.
      where <- \(certain) {
        if (nrow(inc) == 0) {
          return(NULL)
        }
        # Each gap in its own words: after which recorded line, how many lines,
        # and — once the scan length is known — how far that shifts everything
        # below it.
        gaps <- purrr::map_chr(seq_len(nrow(inc)), \(i) {
          shift <- if (is.na(yres_moved)) {
            ""
          } else {
            sprintf(", %.1f mm", inc$count[[i]] * yres_moved / 1000)
          }
          sprintf(
            "%s after line %s%s",
            fmt_count(inc$count[[i]]),
            fmt_count(inc$frame[[i]]),
            shift
          )
        })
        # A bad capture can hold hundreds of incidents (222 on one archive
        # scan); the first few say where the damage starts, and the log has the
        # rest.
        shown <- utils::head(gaps, 3)
        rest <- length(gaps) - length(shown)
        listed <- paste0(
          paste(shown, collapse = "; "),
          if (rest > 0) {
            sprintf(
              "; and %s more gaps (%s lines) listed in the log",
              fmt_count(rest),
              fmt_count(sum(inc$count[-seq_along(shown)]))
            )
          }
        )
        if (certain) {
          paste0(
            " Missing lines: ",
            listed,
            ". Everything below a gap lies deeper than its line index says."
          )
        } else {
          paste0(
            " If it did keep moving, lines are missing (",
            listed,
            ") and everything below a gap lies deeper than its line index says."
          )
        }
      }

      text <- switch(
        clock[["verdict"]],
        moved = paste0(
          "The scan clock includes the gap, so the stage kept moving: the true",
          " pixel size is ",
          um(yres_moved),
          ", not the ",
          um(g$yres),
          " that length ÷ recorded lines gives.",
          where(TRUE)
        ),
        clock_excludes = paste0(
          "The scan clock covers the recorded frames only, so hsical cannot tell",
          " whether the stage waited: the pixel size is ",
          um(g$yres),
          " if it did, ",
          um(yres_moved),
          " if it kept moving.",
          where(FALSE)
        ),
        too_short = sprintf(
          "The gap is %.1f s, too short for the scan clock to show whether the stage kept moving; either way the pixel size changes by %.2f%%.",
          clock[["drop_s"]],
          100 * n / recorded
        ),
        no_times = paste0(
          "The header gives no usable scan times, so hsical cannot tell whether",
          " the stage kept moving.",
          where(FALSE)
        )
      )

      # Information only: yres in the sidecar stays length / nrow on every
      # capture, and the remedy is a new scan, not a corrected number.
      shiny::div(
        class = "small text-body mt-1",
        text,
        shiny::strong(" Rescan to get a clean capture.")
      )
    }

    shiny::tagList(
      row("capture", cap$target),
      row("WHITEREF", cap$white),
      row("DARKREF", cap$dark),
      row(".log", cap$log),
      dropped_row(frames())
    )
  })

  output$spectral_chip <- shiny::renderText({
    wl <- spectral()$wavelengths
    if (is.null(wl) || length(wl) == 0) {
      return("no .hdr loaded")
    }
    sprintf("%d bands, %.1f\u2013%.1f nm", length(wl), min(wl), max(wl))
  })

  output$cal_pack_note <- shiny::renderText({
    cal_pack() %||% "no calibration pack in the header"
  })

  # ---- Save ------------------------------------------------------------
  shiny::observeEvent(input$save_dir_btn, {
    d <- shinyFiles::parseDirPath(volumes, input$save_dir_btn)
    if (length(d) && nzchar(d)) {
      save_dir(d)
    }
  })

  output$save_target <- shiny::renderText({
    dir <- save_dir()
    nm <- nz(input$name)
    if (is.null(dir) || is.null(nm)) {
      return("\u2014 load a .hdr or pick a folder")
    }
    file.path(dir, paste0(nm, ".yaml"))
  })

  shiny::observeEvent(input$save, {
    dir <- save_dir()
    nm <- nz(input$name)
    if (is.null(dir) || is.null(nm)) {
      shiny::showNotification(
        "Need a name and a save folder before saving.",
        type = "warning"
      )
      return()
    }
    filename <- file.path(dir, paste0(nm, ".yaml"))

    sp <- spectral()
    g <- geom()
    args <- list(
      name = nm,
      sensor_type = nz(input$sensor_type),
      manufacturer = nz(input$manufacturer),
      # "Other" is a marker for the radio, never a lens name.
      lens = if (identical(input$lens, LENS_OTHER)) {
        nz(input$lens_other)
      } else {
        nz(input$lens)
      },
      calibration_pack = cal_pack(),
      session_id = nz(input$session_id),
      operator = nz(input$operator),
      campaign_prefix = nz(input$campaign_prefix),
      dataset_name = nz(input$dataset_name),
      nrow = nz(input$nrow),
      ncol = nz(input$ncol),
      nlyr = nz(input$nlyr),
      # Derived from this scan's own motor positions and FOV — measured, not
      # nominal, which is exactly what the sidecar asks these fields to be.
      xres = nz(round(g$xres, 2)),
      yres = nz(round(g$yres, 2)),
      aspect_ratio = nz(round(g$aspect_ratio, 4)),
      spectral_resolution_nm = nz(input$spectral_resolution_nm),
      frame_rate_hz = nz(input$frame_rate_hz),
      et_target_ms = nz(input$et_target_ms),
      et_white_ms = nz(input$et_white_ms),
      target_start_mm = nz(input$target_start_mm),
      target_stop_mm = nz(input$target_stop_mm),
      fov_mm = nz(input$fov_mm),
      camera_position_mm = nz(input$camera_position_mm),
      stage_position_mm = nz(input$stage_position_mm),
      scanning_speed_mm_s = nz(input$scanning_speed_mm_s),
      spectral_binning = nz(input$spectral_binning),
      spatial_binning = nz(input$spatial_binning),
      dropped_frames = nz(input$dropped_frames),
      gcp_count = nz(input$gcp_count),
      wavelengths = sp$wavelengths,
      fwhm = sp$fwhm
    )

    res <- tryCatch(
      {
        md <- do.call(HSItools::hsi_create_metadata, args)
        HSItools::hsi_write_metadata(
          md,
          filename = filename,
          overwrite = isTRUE(input$overwrite)
        )
        filename
      },
      error = \(e) e
    )

    if (inherits(res, "error")) {
      shiny::showNotification(
        conditionMessage(res),
        type = "error",
        duration = NULL
      )
    } else {
      shiny::showNotification(paste("Saved", res), type = "message")
      purrr::walk(PER_CAPTURE_TEXT, \(id) {
        shiny::updateTextInput(session, id, value = "")
      })
      purrr::walk(PER_CAPTURE_NUMERIC, \(id) {
        shiny::updateNumericInput(session, id, value = NA)
      })
      spectral(NULL)
      frames(NULL)
      found(NULL)
    }
  })

  shiny::observeEvent(input$clear_session, {
    purrr::walk(SESSION_TEXT, \(id) {
      shiny::updateTextInput(session, id, value = "")
    })
    purrr::walk(SESSION_NUMERIC, \(id) {
      shiny::updateNumericInput(session, id, value = NA)
    })
    shiny::updateRadioButtons(
      session,
      "sensor_type",
      selected = character(0),
      inline = TRUE
    )
    shiny::updateRadioButtons(
      session,
      "lens",
      choices = LENS_OTHER,
      selected = character(0),
      inline = TRUE
    )
    shiny::updateTextInput(session, "lens_other", value = "")
    shiny::updateTextInput(session, "manufacturer", value = "Specim")
    cal_pack(NULL)
  })

  # ---- Ruler -------------------------------------------------------------
  # Marks clicked on the rulers in the loaded capture, and the pixel size they
  # give. Reads one raw band, for display only.
  #
  # Two coordinate systems, and one place where they meet. The plots are drawn in
  # image units, where the first pixel runs from 0 to 1; a mark is stored as a
  # pixel position, where 0 is the centre of the first pixel. CalMarker's
  # marks.csv files use the same convention, so it must not change.
  to_pixel <- \(v) round(v - 0.5, 1)
  to_image <- \(p) p + 0.5

  no_marks <- data.frame(
    ruler = character(0),
    mm = numeric(0),
    col = numeric(0),
    line = numeric(0),
    # Already in marks.csv.
    saved = logical(0)
  )
  # Both rulers' marks in one table, so switching rulers keeps them.
  rul_marks <- shiny::reactiveVal(no_marks)
  # The clicked position still waiting for its printed number.
  rul_pending <- shiny::reactiveVal(NULL)
  # Middle of the zoomed view, in image units. NULL is the top of the scan.
  rul_centre <- shiny::reactiveVal(NULL)

  # What "Use on Scan" handed over: fov_mm and yres, each NULL if not used.
  rul_used <- shiny::reactiveVal(list())

  # The FOV goes into the Scan field itself, so it is the ruler's for as long as
  # nobody has typed over it.
  fov_from_ruler <- shiny::reactive({
    fov <- rul_used()[["fov_mm"]]
    !is.null(fov) && identical(as.numeric(input$fov_mm), fov)
  })

  # Marks belong to the capture they were clicked on, and so does what they
  # measured. The FOV field is carried between scans, so a ruler's FOV left in it
  # would pass for a typed one on the next scan.
  shiny::observeEvent(
    found(),
    {
      if (fov_from_ruler()) {
        shiny::updateNumericInput(session, "fov_mm", value = NA)
      }
      rul_used(list())
      rul_marks(no_marks)
      rul_pending(NULL)
      rul_centre(NULL)
      shiny::updateNumericInput(session, "rul_mm", value = NA)
    },
    ignoreNULL = FALSE
  )

  # The band the rulers are read in: path, index and wavelength.
  rul_band <- shiny::reactive({
    cap <- found()
    wl <- spectral()[["wavelengths"]]
    shiny::req(cap, length(wl) > 0)
    path <- envi_data(cap[["target"]])
    shiny::req(path)

    target <- if (max(wl) < RULER_VNIR_MAX_NM) {
      RULER_BAND_NM[["VNIR"]]
    } else {
      RULER_BAND_NM[["SWIR"]]
    }
    index <- which.min(abs(wl - target))
    list(path = path, index = index, nm = wl[[index]])
  })

  # Reactives are read into a variable before they reach terra: with no scan
  # loaded they stop quietly, but inside a terra call that turns into an error.
  rul_source <- shiny::reactive({
    band <- rul_band()
    terra::rast(band[["path"]], lyrs = band[["index"]])
  })

  output$rul_source_label <- shiny::renderText({
    cap <- found()
    if (is.null(cap)) {
      return("no scan loaded")
    }
    if (length(spectral()[["wavelengths"]]) == 0) {
      return("the header lists no wavelengths, so there is no band to show")
    }
    if (is.null(envi_data(cap[["target"]]))) {
      return("no data file beside the header")
    }
    sprintf("%s, %.0f nm", basename(cap[["target"]]), rul_band()[["nm"]])
  })

  # Whole scan, decimated by terra during the read.
  rul_overview <- shiny::reactive({
    src <- rul_source()
    src |>
      terra::spatSample(size = 4e5, method = "regular", as.raster = TRUE) |>
      terra::as.matrix(wide = TRUE) |>
      ruler_grey()
  })

  # What the zoomed view shows, in image units. Sized from the plot itself, so
  # one image pixel is always a whole number of screen pixels.
  rul_box <- shiny::reactive({
    width <- session$clientData[["output_rul_view_width"]]
    height <- session$clientData[["output_rul_view_height"]]
    shiny::req(width > 0, height > 0)
    zoom <- as.numeric(input$rul_zoom)
    src <- rul_source()
    n_col <- terra::ncol(src)
    centre <- rul_centre() %||% c(n_col / 2, 0)

    list(
      col = ruler_window(centre[[1]], width / zoom, n_col),
      line = ruler_window(centre[[2]], height / zoom, terra::nrow(src))
    )
  })

  # The view's pixels at full resolution. Whole pixels are read, so the edges can
  # stick out of the view by part of a pixel; the plot clips them.
  rul_tile <- shiny::reactive({
    src <- rul_source()
    box <- rul_box()
    col <- c(
      max(floor(box$col[[1]]), 0),
      min(ceiling(box$col[[2]]), terra::ncol(src))
    )
    line <- c(
      max(floor(box$line[[1]]), 0),
      min(ceiling(box$line[[2]]), terra::nrow(src))
    )

    values <- terra::values(
      src,
      row = line[[1]] + 1,
      nrows = diff(line),
      col = col[[1]] + 1,
      ncols = diff(col)
    )
    list(
      col = col,
      line = line,
      image = matrix(values, ncol = diff(col), byrow = TRUE) |> ruler_grey()
    )
  })

  # An empty plot in image units, first line at the top and no margins, so the
  # image fills it edge to edge.
  rul_canvas <- function(col, line) {
    graphics::par(mar = c(0, 0, 0, 0), bg = SURFACE_GROUND)
    graphics::plot(
      NA,
      xlim = col,
      ylim = rev(line),
      xaxs = "i",
      yaxs = "i",
      axes = FALSE,
      ann = FALSE
    )
  }

  # Marks of the ruler being worked on, with their row in the full table.
  rul_shown <- shiny::reactive({
    marks <- rul_marks()
    row <- which(marks$ruler == input$rul_ruler)
    cbind(marks[row, ], row = row)
  })

  # Both fits, each NULL until it has enough marks.
  rul_fits <- shiny::reactive({
    marks <- rul_marks()
    src <- rul_source()
    size <- c(col = terra::ncol(src), line = terra::nrow(src))
    purrr::imap(RULERS, \(ruler, id) {
      own <- marks[marks$ruler == id, ]
      ruler_fit(
        own$mm,
        own[[ruler$axis]],
        size[[ruler$axis]],
        ruler$degree
      )
    })
  })

  rul_flags <- shiny::reactive({
    rul_fits()[[input$rul_ruler]][["flagged"]] %||%
      rep(FALSE, nrow(rul_shown()))
  })

  output$rul_strip <- shiny::renderPlot({
    src <- rul_source()
    n_col <- terra::ncol(src)
    n_line <- terra::nrow(src)
    rul_canvas(c(0, n_col), c(0, n_line))
    graphics::rasterImage(rul_overview(), 0, n_line, n_col, 0)

    marks <- rul_shown()
    graphics::points(
      to_image(marks$col),
      to_image(marks$line),
      pch = 16,
      col = ifelse(rul_flags(), "red", "green")
    )
    box <- rul_box()
    graphics::rect(
      box$col[[1]],
      box$line[[2]],
      box$col[[2]],
      box$line[[1]],
      border = "orange",
      lwd = 2
    )
  })

  output$rul_view <- shiny::renderPlot({
    box <- rul_box()
    tile <- rul_tile()
    rul_canvas(box$col, box$line)
    graphics::rasterImage(
      tile$image,
      tile$col[[1]],
      tile$line[[2]],
      tile$col[[2]],
      tile$line[[1]],
      interpolate = FALSE
    )

    # A short bar over each mark, in the direction of the ruler's own ticks.
    across <- input$rul_ruler == "across"
    bar <- function(col, line, half, colour) {
      x <- to_image(col)
      y <- to_image(line)
      graphics::segments(
        x - if (across) 0 else half,
        y - if (across) half else 0,
        x + if (across) 0 else half,
        y + if (across) half else 0,
        col = colour,
        lwd = 2
      )
    }
    # Bar length follows the zoom, so it looks the same at every zoom.
    half <- diff(box$line) / 40

    marks <- rul_shown()
    if (nrow(marks) > 0) {
      colour <- ifelse(rul_flags(), "red", "green")
      bar(marks$col, marks$line, half, colour)
      # The number beside the bar, on black so it reads over ticks and paper.
      width <- graphics::strwidth(marks$mm, cex = 1.3, font = 2)
      x <- to_image(marks$col) + if (across) 0 else 1.5 * half + width / 2
      y <- to_image(marks$line) - if (across) 2 * half else 0
      graphics::rect(
        x - 0.6 * width,
        y - 0.7 * half,
        x + 0.6 * width,
        y + 0.7 * half,
        col = "black",
        border = NA
      )
      graphics::text(x, y, marks$mm, col = colour, cex = 1.3, font = 2)
    }
    pending <- rul_pending()
    if (!is.null(pending)) {
      bar(pending[["col"]], pending[["line"]], 1.5 * half, "orange")
    }
  })

  shiny::observeEvent(input$rul_strip_click, {
    click <- input$rul_strip_click
    rul_centre(c(click$x, click$y))
  })

  shiny::observeEvent(input$rul_view_click, {
    click <- input$rul_view_click
    src <- rul_source()
    # A narrow image leaves empty ground beside it in the view.
    shiny::req(
      click$x >= 0,
      click$x < terra::ncol(src),
      click$y >= 0,
      click$y < terra::nrow(src)
    )
    rul_pending(c(col = to_pixel(click$x), line = to_pixel(click$y)))
  })

  # A half-made mark does not carry over to the other ruler.
  shiny::observeEvent(input$rul_ruler, rul_pending(NULL), ignoreInit = TRUE)

  output$rul_pending <- shiny::renderText({
    pending <- rul_pending()
    if (is.null(pending)) {
      return("No tick clicked.")
    }
    ruler <- RULERS[[input$rul_ruler]]
    sprintf("%s %.1f clicked.", ruler$pixel, pending[[ruler$axis]])
  })

  shiny::observeEvent(input$rul_add, {
    pending <- rul_pending()
    mm <- nz(input$rul_mm)
    if (is.null(pending) || is.null(mm)) {
      shiny::showNotification(
        if (is.null(pending)) {
          "Click a tick in the view first."
        } else {
          "Type the tick's value in mm."
        },
        type = "warning"
      )
      return()
    }
    if (mm %in% rul_shown()$mm) {
      shiny::showNotification(
        paste(mm, "mm is already marked on this ruler."),
        type = "warning"
      )
      return()
    }

    rul_marks(rbind(
      rul_marks(),
      data.frame(
        ruler = input$rul_ruler,
        mm = mm,
        col = pending[["col"]],
        line = pending[["line"]],
        saved = FALSE
      )
    ))
    rul_pending(NULL)
    shiny::updateNumericInput(session, "rul_mm", value = NA)
  })

  shiny::observeEvent(input$rul_remove, {
    marks <- rul_marks()
    shiny::req(input$rul_remove %in% seq_len(nrow(marks)))
    rul_marks(marks[-input$rul_remove, ])
    if (marks$saved[[input$rul_remove]]) {
      shiny::showNotification(
        "This mark is already in marks.csv. Delete its row there too.",
        type = "warning"
      )
    }
  })

  # Beside the capture folders, so one session's captures share one file.
  rul_csv <- shiny::reactive({
    cap <- found()
    if (!is.null(cap)) {
      file.path(dirname(cap[["scan_root"]]), "marks.csv")
    }
  })
  output$rul_csv <- shiny::renderText(rul_csv())

  shiny::observeEvent(input$rul_save, {
    marks <- rul_marks()
    by <- nz(input$rul_clicked_by)
    fresh <- marks[!marks$saved, ]
    problem <- if (nrow(marks) == 0) {
      "There are no marks to add."
    } else if (nrow(fresh) == 0) {
      "These marks are already in marks.csv."
    } else if (is.null(by)) {
      "Fill in Clicked by first."
    }
    if (!is.null(problem)) {
      shiny::showNotification(problem, type = "warning")
      return()
    }

    path <- rul_csv()
    scan_id <- tools::file_path_sans_ext(basename(found()[["target"]]))
    band <- rul_band()
    res <- tryCatch(
      append_marks(path, scan_id, band[["nm"]], by, fresh),
      error = \(e) e
    )
    if (inherits(res, "error")) {
      shiny::showNotification(
        conditionMessage(res),
        type = "error",
        duration = NULL
      )
      return()
    }
    marks$saved <- TRUE
    rul_marks(marks)
    shiny::showNotification(
      sprintf(
        "Added %d %s to %s",
        nrow(fresh),
        if (nrow(fresh) == 1) "mark" else "marks",
        path
      ),
      type = "message"
    )
  })

  # Fills the gaps on Scan and nothing else: a logged value always wins, and
  # start and stop are never made up.
  shiny::observeEvent(input$rul_use, {
    fits <- rul_fits()
    used <- rul_used()
    done <- character(0)
    kept <- character(0)

    if (!is.null(fits$across)) {
      if (is.null(nz(input$fov_mm)) || fov_from_ruler()) {
        used$fov_mm <- round(fits$across$length_mm, 2)
        shiny::updateNumericInput(session, "fov_mm", value = used$fov_mm)
        done <- c(done, "FOV")
      } else {
        kept <- c(kept, "Scan already has an FOV, so that one stays.")
      }
    }
    if (!is.null(fits$along)) {
      if (
        is.null(nz(input$target_start_mm)) && is.null(nz(input$target_stop_mm))
      ) {
        used$yres <- fits$along$um_per_px
        done <- c(done, "along-track pixel size")
      } else {
        kept <- c(
          kept,
          "Scan already has start/stop, so the along-track pixel size comes from those."
        )
      }
    }

    rul_used(used)
    shiny::showNotification(
      paste(
        c(
          if (length(done) > 0) {
            paste0("Now on Scan: ", paste(done, collapse = " and "), ".")
          },
          kept
        ),
        collapse = " "
      ),
      type = if (length(kept) > 0) "warning" else "message"
    )
  })

  output$rul_result <- shiny::renderUI({
    shiny::req(rul_source())
    fits <- rul_fits()
    marks <- rul_shown()
    ruler <- RULERS[[input$rul_ruler]]

    # The error estimate needs one mark more than the fit does.
    with_error <- function(value, error, digits, unit) {
      number <- \(v) formatC(v, format = "f", digits = digits)
      if (is.na(error)) {
        paste(number(value), unit)
      } else {
        paste(number(value), "\u00b1", number(error), unit)
      }
    }

    line <- function(label, value) {
      shiny::div(
        class = "d-flex justify-content-between",
        shiny::span(class = "text-muted", label),
        shiny::strong(value)
      )
    }

    # The measured value against the one logged on Scan, when there is one. A
    # value that came from the ruler itself has nothing to be compared with.
    check <- function(id, measured, logged, digits, unit) {
      if (is.null(logged)) {
        return(NULL)
      }
      off <- round(100 * (measured / logged - 1), 2)
      shiny::tagList(
        line("Logged on Scan", with_error(logged, NA, digits, unit)),
        line(
          "Ruler against logged",
          shiny::span(
            class = if (abs(off) > RULER_CHECK_PCT[[id]]) "text-warning",
            sprintf("%+.2f%%", off)
          )
        )
      )
    }
    g <- geom()
    logged_fov <- if (!g$xres_from_ruler) nz(input$fov_mm)
    logged_yres <- if (!g$yres_from_ruler) nz(g$yres)
    dropped <- nz(input$dropped_frames) %||% 0

    block <- function(id, title, values) {
      fit <- fits[[id]]
      need <- RULERS[[id]]$degree + 1
      have <- sum(rul_marks()$ruler == id)
      shiny::div(
        class = "mb-3",
        shiny::div(class = "border-bottom mb-1", shiny::strong(title)),
        if (!is.null(fit)) {
          shiny::tagList(
            values(fit),
            line("Marks cover", sprintf("%.0f%%", 100 * fit$span)),
            if (!is.na(fit$sd_px)) {
              line(
                "Click scatter (aim for under 0.5)",
                sprintf("%.2f px", fit$sd_px)
              )
            }
          )
        } else if (have < need) {
          shiny::div(
            class = "text-muted",
            sprintf("%d of at least %d marks.", have, need)
          )
        } else {
          shiny::div(
            class = "text-muted",
            "These marks lie too close together to measure anything."
          )
        }
      )
    }

    both <- !is.null(fits$across) && !is.null(fits$along)

    shiny::div(
      class = "small",
      block("across", "Across the scan", \(fit) {
        shiny::tagList(
          line("FOV", with_error(fit$length_mm, fit$length_se, 2, "mm")),
          line(
            "Pixel size",
            with_error(fit$um_per_px, fit$um_per_px_se, 2, "\u00b5m")
          ),
          check("across", fit$length_mm, logged_fov, 2, "mm")
        )
      }),
      block("along", "Along the scan", \(fit) {
        shiny::tagList(
          line(
            "Pixel size",
            with_error(fit$um_per_px, fit$um_per_px_se, 3, "\u00b5m")
          ),
          line(
            "Scan length",
            with_error(fit$length_mm, fit$length_se, 2, "mm")
          ),
          check("along", fit$um_per_px, logged_yres, 3, "\u00b5m"),
          # Dropped frames make the two disagree without either being wrong.
          if (!is.null(logged_yres) && dropped > 0) {
            line("Dropped frames", fmt_count(dropped))
          }
        )
      }),
      if (both) {
        shiny::div(
          class = "mb-3",
          line(
            "Aspect ratio",
            sprintf("%.3f", fits$along$um_per_px / fits$across$um_per_px)
          )
        )
      },
      if (!is.null(fits$across) || !is.null(fits$along)) {
        shiny::actionButton(
          "rul_use",
          "Use on Scan",
          class = "btn-primary btn-sm mb-3"
        )
      },
      shiny::div(
        class = "text-muted mb-3",
        if (input$rul_ruler == "across") {
          "Spread the marks over the whole width."
        } else {
          "Mark near both ends of the scan. Any column will do."
        }
      ),
      if (any(rul_flags())) {
        shiny::div(
          class = "text-danger mb-2",
          "Check the marks in red: a wrong click or a misread number."
        )
      },
      if (nrow(marks) > 0) {
        resid <- fits[[input$rul_ruler]][["resid_px"]]
        shiny::tags$table(
          class = "table table-sm align-middle",
          shiny::tags$thead(shiny::tags$tr(
            shiny::tags$th("mm"),
            shiny::tags$th(ruler$pixel),
            shiny::tags$th("Off by (px)"),
            shiny::tags$th("")
          )),
          shiny::tags$tbody(purrr::map(order(marks$mm), \(i) {
            # On the cells: Bootstrap colours those itself, over the row.
            red <- if (rul_flags()[[i]]) "text-danger fw-bold"
            shiny::tags$tr(
              shiny::tags$td(class = red, marks$mm[[i]]),
              shiny::tags$td(
                class = red,
                sprintf("%.1f", marks[[ruler$axis]][[i]])
              ),
              shiny::tags$td(
                class = red,
                if (!is.null(resid)) sprintf("%+.2f", resid[[i]])
              ),
              shiny::tags$td(
                class = "text-end",
                shiny::tags$button(
                  class = "btn btn-sm btn-link p-0",
                  title = "Remove this mark",
                  onclick = sprintf(
                    "Shiny.setInputValue('rul_remove', %d, {priority: 'event'});",
                    marks$row[[i]]
                  ),
                  bsicons::bs_icon("x-lg")
                )
              )
            )
          }))
        )
      }
    )
  })

  # ---- Review: read one sidecar back, edit it, write it in place --------
  shiny::observeEvent(input$review_yaml, {
    fi <- shinyFiles::parseFilePaths(volumes, input$review_yaml)
    if (nrow(fi) == 0) {
      return()
    }
    path <- fi$datapath[[1]]
    md <- tryCatch(HSItools::hsi_read_metadata(path), error = \(e) e)
    if (inherits(md, "error")) {
      shiny::showNotification(
        conditionMessage(md),
        type = "error",
        duration = NULL
      )
      review_md(NULL)
      review_path(NULL)
      shiny::updateActionButton(session, "review_save", disabled = TRUE)
      return()
    }
    review_md(md)
    review_path(path)
    shiny::updateActionButton(session, "review_save", disabled = FALSE)
  })

  output$review_path_label <- shiny::renderText({
    review_path() %||% "no sidecar loaded"
  })

  # One editable input per scalar field, typed from REVIEW_NUMERIC; vectors and
  # schema_version are read-only summaries. Fields absent from the sidecar still
  # render (as NA/blank), so a value forgotten at save time can be added here.
  output$review_editor <- shiny::renderUI({
    md <- review_md()
    if (is.null(md)) {
      return(shiny::span(class = "text-muted", "No sidecar loaded."))
    }
    field_ui <- function(f) {
      v <- md[[f]]
      id <- paste0("rev_", f)
      if (f %in% REVIEW_READONLY) {
        summary <- if (is.null(v) || length(v) == 0) {
          "\u2014"
        } else if (length(v) > 1) {
          sprintf(
            "%d values, %s\u2013%s",
            length(v),
            format(min(v)),
            format(max(v))
          )
        } else {
          as.character(v)
        }
        return(shiny::div(
          class = "text-muted small",
          shiny::strong(f),
          ": ",
          summary
        ))
      }
      if (f %in% REVIEW_NUMERIC) {
        shiny::numericInput(id, f, value = if (is.null(v)) NA else v)
      } else {
        shiny::textInput(id, f, value = if (is.null(v)) "" else as.character(v))
      }
    }
    do.call(
      bslib::layout_column_wrap,
      c(list(width = 1 / 4), purrr::map(names(md), field_ui))
    )
  })

  # Save: fold each edited scalar back into the loaded object (blank -> absent),
  # leaving schema_version and the spectral vectors as read. HSItools validates
  # on write, so an out-of-range edit aborts with its own message.
  shiny::observeEvent(input$review_save, {
    md <- review_md()
    path <- review_path()
    if (is.null(md) || is.null(path)) {
      shiny::showNotification(
        "Load a sidecar before saving.",
        type = "warning"
      )
      return()
    }
    for (f in names(md)) {
      if (f %in% REVIEW_READONLY) {
        next
      }
      md[f] <- list(nz(input[[paste0("rev_", f)]]))
    }
    res <- tryCatch(
      HSItools::hsi_write_metadata(md, filename = path, overwrite = TRUE),
      error = \(e) e
    )
    if (inherits(res, "error")) {
      shiny::showNotification(
        conditionMessage(res),
        type = "error",
        duration = NULL
      )
    } else {
      shiny::showNotification(paste("Saved", path), type = "message")
      review_md(md)
    }
  })

  # ---- Saturation screening ----------------------------------------------
  # A screen of the capture already loaded on the Scan panel, and nothing else:
  # load the core scan to judge the specimen, load the white reference session
  # scan to judge the reference. The WHITEREF sibling is never screened — Lumo
  # captures it at the specimen's integration time, so it clips by design.

  output$sat_source_label <- shiny::renderText({
    cap <- found()
    if (is.null(cap)) "no scan loaded" else basename(cap[["target"]])
  })

  output$sat_limit_label <- shiny::renderText({
    pct <- input$sat_percent
    if (is.null(pct) || is.na(pct)) {
      return("")
    }
    paste0(
      "= ",
      round(SATURATION_CEILING * pct / 100),
      " DN of ",
      SATURATION_CEILING
    )
  })

  # Full-resolution dimensions of the loaded capture. Opening is lazy, so this
  # costs a header read.
  sat_source <- shiny::reactive({
    cap <- found()
    shiny::req(cap)
    path <- envi_data(cap[["target"]])
    shiny::req(path)
    terra::rast(path)
  })

  # Decimated three-band preview. terra pushes the decimation down into the GDAL
  # read, so this stays under a second even on a 50 GB capture; a full-resolution
  # three-band read would seek once per line per band through BIL data.
  sat_preview <- shiny::reactive({
    cap <- found()
    shiny::req(cap)
    wl <- spectral()[["wavelengths"]]
    shiny::req(length(wl) > 0)
    path <- envi_data(cap[["target"]])
    shiny::req(path)

    targets <- PREVIEW_COMPOSITES[[input$sat_composite %||% "RGB"]]
    idx <- purrr::map_int(targets, \(w) which.min(abs(wl - w)))

    terra::rast(path, lyrs = idx) |>
      terra::spatSample(size = 4e5, method = "regular", as.raster = TRUE)
  })

  # The screen on show, map and verdict both, is held in its own value rather
  # than read from sat_result(): an eventReactive sits in a pending state until
  # its button is pressed, so reading one inside the plot would keep the preview
  # blank until the first screen, and it holds its last value until pressed
  # again. Loading another capture drops the screen, which belongs to the
  # capture it was measured on.
  sat_shown <- shiny::reactiveVal(NULL)

  shiny::observeEvent(
    found(),
    {
      sat_shown(NULL)
      # The brush is kept across redraws, so a new capture is the one place it
      # has to go: its coordinates are line and sample indices of the capture it
      # was drawn on, and brush_window() would clamp a stale rectangle into a
      # plausible-looking region of the wrong scan.
      session$resetBrush("sat_brush")
    },
    ignoreNULL = FALSE
  )

  shiny::observeEvent(sat_result(), sat_shown(sat_result()))

  # Long axis horizontal, aspect deliberately broken: a 24339 x 2184 strip drawn
  # true to scale is either an unusable ribbon or an endless scroll. Plot units
  # are full-resolution line and sample indices, so brush coordinates arrive in
  # capture coordinates and need no rescaling from the decimated preview.
  output$sat_preview_plot <- shiny::renderPlot({
    preview <- sat_preview()
    src <- sat_source()
    n_line <- terra::nrow(src)
    n_sample <- terra::ncol(src)

    values <- terra::stretch(preview, minq = 0.02, maxq = 0.98) |>
      terra::values()
    values[is.na(values)] <- 0

    img <- grDevices::rgb(
      values[, 1],
      values[, 2],
      values[, 3],
      maxColorValue = 255
    ) |>
      matrix(
        nrow = terra::nrow(preview),
        ncol = terra::ncol(preview),
        byrow = TRUE
      ) |>
      t()

    graphics::par(mar = c(4, 4, 1, 1))
    graphics::plot(
      NA,
      xlim = c(0, n_line),
      ylim = c(n_sample, 0),
      xlab = "line",
      ylab = "sample",
      xaxs = "i",
      yaxs = "i",
      asp = NA
    )
    graphics::rasterImage(img, 0, n_sample, n_line, 0, interpolate = FALSE)

    # The clipped pixels, washed over the image they came from. Each block keeps
    # its own box, so the blocks draw independently and no ragged aggregation
    # edge has to line up with its neighbour's.
    purrr::walk(sat_shown()[["map"]], \(block) {
      frac <- pmin(block[["map"]] / block[["map_cell"]], 1)
      wash <- grDevices::rgb(
        MAP_RGB[[1]],
        MAP_RGB[[2]],
        MAP_RGB[[3]],
        alpha = round(
          255 *
            ifelse(frac > 0, MAP_ALPHA_FLOOR + MAP_ALPHA_RANGE * sqrt(frac), 0)
        ),
        maxColorValue = 255
      ) |>
        matrix(nrow = nrow(frac), ncol = ncol(frac))

      # Transposed on the way out, the same swap the preview makes: the plot's x
      # is the line and its y is the sample, while the matrix runs the other way.
      graphics::rasterImage(
        t(wash),
        block[["map_box"]][[1]],
        block[["map_box"]][[4]],
        block[["map_box"]][[2]],
        block[["map_box"]][[3]],
        interpolate = FALSE
      )
    })
  })

  sat_result <- shiny::eventReactive(input$sat_run, {
    cap <- found()
    shiny::req(cap)
    path <- envi_data(cap[["target"]])
    shiny::req(path)

    pct <- input$sat_percent
    shiny::req(is.numeric(pct), !is.na(pct))
    limit <- SATURATION_CEILING * pct / 100

    step <- as.integer(input$sat_band_step %||% "1")

    # A fresh handle, because SpatRaster carries a shared pointer and setting a
    # window on the cached one would leak the region of interest into the preview.
    # Bands are chosen at open time: subsetting afterwards would still read the
    # whole cube.
    n_band <- terra::nlyr(terra::rast(path))
    bands <- seq(1, n_band, by = step)
    x <- terra::rast(path, lyrs = bands)
    n_line <- terra::nrow(x)
    n_sample <- terra::ncol(x)
    roi <- brush_window(input$sat_brush, n_line, n_sample)

    # The region to screen, in the raster's own coordinates: the brush rectangle
    # or the whole frame.
    x_min <- if (is.null(roi)) 0 else terra::xmin(roi)
    x_max <- if (is.null(roi)) n_sample else terra::xmax(roi)
    y_min <- if (is.null(roi)) 0 else terra::ymin(roi)
    y_max <- if (is.null(roi)) n_line else terra::ymax(roi)

    # Screened in blocks of lines so the progress bar tracks real work rather
    # than spinning: the collapsed mask is per pixel, so block counts sum to the
    # count for the whole region. Blocks are contiguous line ranges, which is the
    # order the data sits in on disk, and integer edges fall on cell boundaries
    # so the blocks partition the region exactly. Reading runs from the first
    # line to the last.
    # Twelve blocks at most: each window change costs roughly 0.7 s of GDAL
    # re-initialisation, measured at about 20% overhead over fifteen blocks, and
    # twelve updates already read as a moving bar.
    n_block <- max(1, min(12, floor((y_max - y_min) / 200)))
    edges <- round(seq(y_max, y_min, length.out = n_block + 1))

    # One cell size for the whole region, so the map reads as one image rather
    # than as twelve differently-scaled strips. `fact` is c(rows, columns) here
    # — the aggregation factor is documented as "horizontally and vertically"
    # but applies the first element to rows, which is worth knowing before
    # debugging a transposed map.
    fact <- c(
      max(1, floor((y_max - y_min) / MAP_LINES)),
      max(1, floor((x_max - x_min) / MAP_SAMPLES))
    )

    message <- if (step == 1L) {
      "Reading every band"
    } else {
      paste("Reading", length(bands), "of", n_band, "bands")
    }

    shiny::withProgress(message = message, value = 0, {
      tryCatch(
        {
          screened <- purrr::map(seq_len(n_block), \(i) {
            # window(), never crop(): cropping a raw integer capture materialises
            # a copy in the source datatype, which makes terra reserve 65535 as
            # NoData. Every genuinely clipped reading would come back NA and the
            # screen would report a clean scan.
            terra::window(x) <- NULL
            terra::window(x) <- terra::ext(
              x_min,
              x_max,
              edges[[i + 1]],
              edges[[i]]
            )

            mask <- HSItools::hsi_check_saturation(
              x,
              limit = limit,
              collapse = TRUE
            )
            # Aggregated rather than summed outright. terra::aggregate() with
            # fun = "sum" counts the clipped pixels per coarse cell, so summing
            # the cells returns exactly what terra::global() returned — the
            # reported percentage is unchanged — and the grid it produces is the
            # map. Measured at the same time as the plain sum, because the cost
            # here is the read and not the reduction.
            counts <- terra::aggregate(
              mask,
              fact = fact,
              fun = "sum",
              na.rm = TRUE
            )

            # Dimensions come back from the windowed raster, never from the
            # brush: terra snaps the window to cell boundaries, and the brush
            # rectangle is fractional.
            block <- list(
              rows = terra::nrow(x),
              cols = terra::ncol(x),
              cells = terra::ncell(x),
              saturated = sum(terra::values(counts), na.rm = TRUE),
              # Values and a box, not the SpatRaster: a SpatRaster carries a
              # pointer and a window, and nothing outside this loop should hold
              # either. Row 1 of the matrix is the ymax edge and column 1 the
              # xmin edge (both verified by strip identity), and the raster's y
              # runs against the line index, so the box is handed over already
              # in the plot's own line/sample coordinates.
              map = terra::as.matrix(counts, wide = TRUE),
              map_box = c(
                n_line - terra::ymax(counts),
                n_line - terra::ymin(counts),
                terra::xmin(counts),
                terra::xmax(counts)
              ),
              map_cell = prod(fact)
            )

            shiny::incProgress(
              1 / n_block,
              detail = paste("block", i, "of", n_block)
            )

            block
          })

          list(
            limit = limit,
            # Summed rather than derived, so the report describes what was
            # actually read.
            lines = sum(purrr::map_dbl(screened, "rows")),
            samples = screened[[1]][["cols"]],
            cells = sum(purrr::map_dbl(screened, "cells")),
            saturated = sum(purrr::map_dbl(screened, "saturated")),
            roi = !is.null(roi),
            bands = length(bands),
            n_band = n_band,
            map = purrr::map(screened, \(b) b[c("map", "map_box", "map_cell")])
          )
        },
        error = \(e) e
      )
    })
  })

  output$sat_report <- shiny::renderUI({
    res <- sat_shown()
    shiny::req(res)

    if (inherits(res, "error")) {
      return(shiny::div(
        class = "alert alert-danger mt-3 mb-0",
        conditionMessage(res)
      ))
    }

    share <- 100 * res[["saturated"]] / res[["cells"]]

    # Any clipping at all is worth seeing; the tiers only say how loudly.
    theme <- if (res[["saturated"]] == 0) {
      "success"
    } else if (share < 0.1) {
      "warning"
    } else {
      "danger"
    }

    # A sampled screen can miss a saturated pixel but never invent one, so its
    # number is a floor rather than a measurement, and it is worded as one.
    sampled <- res[["bands"]] < res[["n_band"]]

    verdict <- if (res[["saturated"]] == 0 && sampled) {
      "No overexposed pixels found"
    } else if (res[["saturated"]] == 0) {
      "No overexposed pixels"
    } else {
      paste0(
        if (sampled) "At least " else "",
        format(round(share, 3), trim = TRUE),
        "% of pixels overexposed"
      )
    }

    shiny::div(
      class = paste0("alert alert-", theme, " mt-2 mb-0 py-2"),
      shiny::strong(verdict),
      shiny::br(),
      shiny::span(
        class = "small",
        sprintf(
          "%s of %s pixels at or above %g DN, over %s lines x %s samples (%s).",
          format(
            res[["saturated"]],
            big.mark = " ",
            scientific = FALSE,
            trim = TRUE
          ),
          format(
            res[["cells"]],
            big.mark = " ",
            scientific = FALSE,
            trim = TRUE
          ),
          round(res[["limit"]]),
          format(res[["lines"]], big.mark = " ", trim = TRUE),
          format(res[["samples"]], big.mark = " ", trim = TRUE),
          if (res[["roi"]]) "region of interest" else "full frame"
        ),
        if (sampled) {
          sprintf(
            " Screened %s of %s bands, so the count is a lower bound.",
            res[["bands"]],
            res[["n_band"]]
          )
        }
      )
    )
  })

  # ---- Inventory: the whole campaign, and what is still unlogged ---------
  # hsical is the metadata logger, and the question it could not answer was the
  # one asked at the end of a scanning day: which of these captures did I
  # actually write a sidecar for. The panel answers it by reading headers and
  # file names only.

  inventory <- shiny::reactiveVal(NULL)
  inv_root <- shiny::reactiveVal(NULL)

  read_inventory <- function(root) {
    shiny::withProgress(
      message = "Reading capture headers",
      value = 0.5,
      inventory(scan_inventory(root))
    )
  }

  shiny::observeEvent(input$inv_dir, {
    root <- shinyFiles::parseDirPath(volumes, input$inv_dir)
    if (!length(root) || !nzchar(root)) {
      return()
    }
    inv_root(root)
    read_inventory(root)
  })

  # Saving a sidecar does not tell this panel anything, so the operator says so.
  shiny::observeEvent(input$inv_refresh, {
    root <- inv_root()
    shiny::req(root)
    read_inventory(root)
  })

  output$inv_summary <- shiny::renderUI({
    inv <- inventory()
    if (is.null(inv)) {
      return(shiny::span(class = "text-muted", "No folder chosen."))
    }
    if (length(inv) == 0) {
      return(shiny::span(class = "text-muted", "No captures found."))
    }

    logged <- sum(purrr::map_lgl(inv, \(r) !is.null(r[["sidecar"]])))
    missing <- length(inv) - logged

    shiny::tagList(
      shiny::strong(length(inv)),
      if (length(inv) == 1) " capture" else " captures",
      " · ",
      shiny::strong(logged),
      " logged · ",
      # The one number the panel exists to show, so it is the one that carries
      # colour: red while anything is unlogged, and the ordinary body colour the
      # moment nothing is.
      shiny::span(
        class = if (missing > 0) "text-danger fw-bold" else NULL,
        missing,
        " without a sidecar"
      )
    )
  })

  output$inv_table <- shiny::renderUI({
    inv <- inventory()
    if (is.null(inv)) {
      return(shiny::span(
        class = "text-muted",
        "Choose a folder to inventory."
      ))
    }
    if (length(inv) == 0) {
      return(shiny::span(
        class = "text-muted",
        "No captures under that folder. A capture is a .hdr inside a capture/ folder."
      ))
    }

    mark <- function(present, label) {
      shiny::span(
        class = paste("me-2", if (present) "text-success" else "text-danger"),
        bsicons::bs_icon(if (present) "check-lg" else "x-lg"),
        " ",
        label
      )
    }

    num <- function(v) if (is.null(v) || is.na(v)) "—" else format(v)

    rows <- purrr::imap(inv, \(r, i) {
      h <- r[["hdr"]]

      shiny::tags$tr(
        shiny::tags$td(
          shiny::div(basename(r[["scan_root"]])),
          shiny::div(
            class = "small text-muted",
            paste(
              num(h[["acquisition_date"]]),
              if (is.na(h[["start_time"]])) "" else h[["start_time"]]
            ),
            # A white-reference session is a different kind of scan, and saying
            # so here stops it reading as a core someone forgot to log.
            if (r[["is_wr"]]) {
              shiny::span(class = "ms-1", "· white-reference session")
            }
          ),
          # A setting that should hold for the whole session but does not
          # here. Caution, not fault: the operator may have meant it.
          if (length(r[["odd"]]) > 0) {
            shiny::div(
              class = "small text-warning",
              bsicons::bs_icon("exclamation-triangle"),
              paste0(
                " differs from its session: ",
                paste(r[["odd"]], collapse = "; ")
              )
            )
          }
        ),
        shiny::tags$td(num(h[["camera"]])),
        shiny::tags$td(
          class = "small",
          sprintf(
            "%s × %s × %s",
            num(h[["lines"]]),
            num(h[["samples"]]),
            num(h[["bands"]])
          )
        ),
        shiny::tags$td(
          class = "small",
          if (is.na(h[["tint"]])) "—" else paste(round(h[["tint"]], 2), "ms")
        ),
        shiny::tags$td(
          class = paste(
            "small",
            if (any(startsWith(r[["odd"]], "WR ET"))) "text-warning fw-bold"
          ),
          if (is.na(r[["wr_et"]])) "—" else paste(round(r[["wr_et"]], 2), "ms")
        ),
        shiny::tags$td(
          class = "small text-nowrap",
          mark(r[["white"]], "WR"),
          mark(r[["dark"]], "DR"),
          mark(r[["log"]], "log")
        ),
        shiny::tags$td(
          class = "small",
          # Reported without a verdict, and with where it was found: a copy
          # inside the capture is the lab's practice and says the operator put
          # it there, while a sibling is only a folder that happens to sit
          # nearby. Several copies disagree with each other, so that one earns
          # the caution colour — hsical cannot know which the operator meant.
          if (r[["is_wr"]]) {
            shiny::span(class = "text-muted", "—")
          } else if (is.null(r[["wr_session"]])) {
            shiny::span(class = "text-muted", "none found")
          } else if (identical(r[["wr_rule"]], "ambiguous")) {
            shiny::span(
              class = "text-warning",
              title = paste(r[["wr_session"]], collapse = "\n"),
              bsicons::bs_icon("exclamation-triangle"),
              paste0(
                " ",
                length(r[["wr_session"]]),
                " different WR in whiteref/"
              )
            )
          } else {
            shiny::tagList(
              r[["wr_session"]],
              shiny::span(
                class = "text-muted",
                if (identical(r[["wr_rule"]], "nested")) {
                  " (in capture)"
                } else {
                  " (beside)"
                }
              )
            )
          }
        ),
        shiny::tags$td(
          class = "small",
          if (is.null(r[["sidecar"]])) {
            shiny::span(
              class = "text-danger",
              bsicons::bs_icon("x-lg"),
              " not written"
            )
          } else {
            shiny::span(
              class = "text-success",
              bsicons::bs_icon("check-lg"),
              " ",
              basename(r[["sidecar"]])
            )
          }
        ),
        shiny::tags$td(
          # The row index travels, not the path: an integer needs no escaping on
          # its way through JavaScript, and the server is holding the very list
          # it indexes into. `priority: "event"` so loading the same row twice
          # fires twice — an unchanged value is not a reason to do nothing here.
          shiny::tags$button(
            class = "btn btn-sm btn-outline-primary",
            onclick = sprintf(
              "Shiny.setInputValue('inv_load', %d, {priority: 'event'});",
              i
            ),
            "Load"
          )
        )
      )
    })

    shiny::tags$table(
      class = "table table-sm align-middle",
      shiny::tags$thead(shiny::tags$tr(
        shiny::tags$th("Capture"),
        shiny::tags$th("Sensor"),
        shiny::tags$th("Lines × samples × bands"),
        shiny::tags$th("ET"),
        shiny::tags$th("WR ET"),
        shiny::tags$th("References"),
        shiny::tags$th("WR session"),
        shiny::tags$th("Sidecar"),
        shiny::tags$th("")
      )),
      shiny::tags$tbody(rows)
    )
  })

  shiny::observeEvent(input$inv_load, {
    inv <- inventory()
    i <- input$inv_load
    shiny::req(inv, i >= 1, i <= length(inv))

    load_capture(inv[[i]][["path"]])
    # Straight to the panel that just filled in, because loading a capture is
    # only ever the first half of what the operator came to do.
    bslib::nav_select("main_nav", "Scan", session = session)
  })

  # The Scan panel's state can now change while the Scan panel is off screen:
  # the Inventory's Load fills the form and switches tabs inside one observer.
  # An output on a hidden tab is suspended, and a suspension that starts before
  # the value changes and ends with a programmatic nav_select in the same flush
  # leaves the output stale — the form arrived filled in while the discovery
  # list, the save target and the reminders still described an empty app.
  # Loading through the file dialog never showed it, because that path does not
  # move the operator between tabs.
  #
  # These five render text and small markup, so never suspending them costs
  # nothing. Declared here rather than beside each output because
  # shiny::outputOptions() requires the output to exist already.
  purrr::walk(
    c(
      "discovery",
      "save_target",
      "cold_reminders",
      "spectral_chip",
      "cal_pack_note"
    ),
    \(id) shiny::outputOptions(output, id, suspendWhenHidden = FALSE)
  )
}

shiny::shinyApp(ui, server)
