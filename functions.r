# shiny-nametagger
# functions

# create a private working directory for a session inside the app directory
fn_dir <- function(app_dir) {
  wd <- tempfile("session-", tmpdir = app_dir)
  if (!dir.create(wd, recursive = TRUE, mode = "0700")) {
    stop("Working directory could not be created.")
  }
  return(wd)
}

# number of renders that run at the same time, others wait
render_limit <- 2
render_state <- new.env()
render_state$running <- 0

# folder of a downloaded font, with the name that the extension uses
fn_font_dir <- function(wd, font) {
  file.path(wd, "fonts", "google", gsub("[^a-z0-9]+", "-", tolower(font)))
}

# download a font from google fonts, runs in a separate process
# the font is moved to its folder when all files are complete
fn_download_font <- function(font, dir) {
  options(timeout = 120)
  part <- paste0(dir, "-part")
  unlink(part, recursive = TRUE)
  dir.create(part, recursive = TRUE)
  download <- function(url, path) {
    utils::download.file(url, path, method = "libcurl", mode = "wb", quiet = TRUE)
    if (!file.exists(path) || file.size(path) == 0) stop("Download failed.")
  }

  css <- file.path(part, "font.css")
  download(paste0(
    "https://fonts.googleapis.com/css2?family=", gsub(" ", "+", font, fixed = TRUE),
    ":ital,wght@0,400;0,600;0,700;1,400;1,700"
  ), css)
  lines <- readLines(css, warn = FALSE)
  urls <- unique(unlist(regmatches(lines, gregexpr("https://fonts\\.gstatic\\.com/[^)]+\\.(ttf|otf)", lines))))
  if (length(urls) == 0) stop("There are no usable font files.")
  for (i in seq_along(urls)) {
    download(urls[i], file.path(part, paste0("font-", i, ".", tools::file_ext(urls[i]))))
  }
  if (!file.rename(part, dir)) stop("The font could not be saved.")
}

# render preview.qmd in a separate process, returns a promise with the path to the pdf
# temporary files, caches and the log are kept in the working directory
# job is an environment used by fn_render_stop
fn_render <- function(wd, metadata, job = new.env(), timeout = 180) {
  pdf <- file.path(wd, "preview.pdf")
  log <- file.path(wd, "preview.log")
  dirs <- file.path(wd, c("tmp", "cache"))
  for (d in dirs) dir.create(d, showWarnings = FALSE)
  unlink(pdf)
  yaml::write_yaml(metadata, file.path(wd, "preview.yml"), handlers = list(logical = yaml::verbatim_logical))
  # fonts installed on the computer are not used, so that a nametag looks the same everywhere
  env <- c(
    "current", TMPDIR = dirs[1], XDG_CACHE_HOME = dirs[2], DENO_DIR = file.path(dirs[2], "deno"),
    TYPST_IGNORE_SYSTEM_FONTS = "true"
  )

  steps <- list(list(command = quarto::quarto_path(), args = c("render", "preview.qmd", "--metadata-file", "preview.yml")))
  # the extension downloads the selected font, but only with latin, greek and cyrillic letters
  fonts <- intersect(unlist(metadata$font), names(script_fonts))
  fonts <- fonts[!dir.exists(fn_font_dir(wd, fonts))]
  if (length(fonts) > 0) {
    script <- file.path(wd, "download.r")
    dump("fn_download_font", script)
    downloads <- lapply(fonts, function(font) {
      list(
        command = file.path(R.home("bin"), "Rscript"),
        args = c("-e", "a <- commandArgs(TRUE); source(a[1]); fn_download_font(a[2], a[3])", script, font, fn_font_dir(wd, font)),
        # without a font for a writing system, the rest of the text can still be printed
        optional = TRUE
      )
    })
    steps <- c(downloads, steps)
  }

  promises::promise(function(resolve, reject) {
    fail <- function(message) reject(shiny::safeError(message))

    start <- function() {
      if (isTRUE(job$stopped)) return(fail("Rendering was stopped."))
      if (render_state$running >= render_limit) return(later::later(start, 0.3))
      render_state$running <- render_state$running + 1
      job$started <- Sys.time()
      run(1)
    }

    finish <- function(message = NULL) {
      render_state$running <- render_state$running - 1
      if (is.null(message)) resolve(pdf) else fail(message)
    }

    run <- function(i) {
      job$process <- tryCatch(
        processx::process$new(
          steps[[i]]$command, steps[[i]]$args,
          wd = wd, env = env, stdout = log, stderr = "2>&1", cleanup_tree = TRUE
        ),
        error = function(e) NULL
      )
      if (is.null(job$process)) return(finish("Quarto could not be started."))
      wait(i)
    }

    wait <- function(i) {
      late <- difftime(Sys.time(), job$started, units = "secs") > timeout
      if (job$process$is_alive() && !late) return(later::later(function() wait(i), 0.2))
      if (late) try(job$process$kill_tree(), silent = TRUE)
      if (isTRUE(job$stopped)) return(finish("Rendering was stopped."))
      if (late) return(finish("The PDF took too long to create."))
      failed <- !identical(job$process$get_exit_status(), 0L)
      if (failed && !isTRUE(steps[[i]]$optional)) return(finish(fn_render_error(log)))
      if (i < length(steps)) return(run(i + 1))
      finish(if (!file.exists(pdf)) fn_render_error(log))
    }

    start()
  })
}

# Delete the directory of a session
# A process that was just stopped can still write a file, so the directory is deleted again later.
# dir Path to the directory
fn_remove_dir <- function(dir) {
  unlink(dir, recursive = TRUE)
  for (delay in c(1, 5)) later::later(function() unlink(dir, recursive = TRUE), delay)
  invisible()
}

# Delete a directory once this R process is gone
# 
# R does not run any code when it is killed or when its terminal is closed. A small background
# process waits for R to exit and then deletes the directory. It ignores the signals that stop R.
# dir Path to the directory, normally the temporary directory of this R process
fn_clean_after_exit <- function(dir) {
  if (.Platform$OS.type != "unix") return(invisible())
  script <- "trap '' HUP INT TERM; while kill -0 \"$1\" 2>/dev/null; do sleep 2; done; rm -rf -- \"$2\""
  system2(
    "sh", c("-c", shQuote(script), "sh", Sys.getpid(), shQuote(normalizePath(dir))),
    wait = FALSE, stdout = FALSE, stderr = FALSE
  )
  invisible()
}

# stop a render that is running or waiting
fn_render_stop <- function(job) {
  job$stopped <- TRUE
  if (is.null(job$process)) return(invisible())
  try(job$process$kill_tree(), silent = TRUE)
  # files can be written until the process has ended
  job$process$wait(2000)
  invisible()
}

# reason for a failed render, only messages written by the extension are shown
fn_render_error <- function(log) {
  x <- if (file.exists(log)) readLines(log, warn = FALSE) else character()
  x <- grep("assertion failed: ", x, value = TRUE)
  if (length(x) > 0) {
    reason <- gsub("\033\\[[0-9;]*m", "", sub("^.*assertion failed: ", "", x[1]))
    return(paste0("The PDF could not be created: ", reason, "."))
  }
  "The PDF could not be created. Check the settings and uploaded images."
}

# characters that are not in the font, as reported by the extension
fn_missing_characters <- function(wd) {
  log <- file.path(wd, "preview.log")
  x <- if (file.exists(log)) readLines(log, warn = FALSE, encoding = "UTF-8") else character()
  x <- grep("characters not in the font: ", x, value = TRUE, fixed = TRUE)
  if (length(x) > 0) sub("\\. They are printed.*$", "", sub("^.*characters not in the font: ", "", x[1]))
}

# return version
fn_version <- function() {
  return("v1.3.0")
}

# numeric settings, the limits are used by the inputs and checked before rendering
number_settings <- list(
  in_logo_left_height = list(label = "Logo left height", slider = TRUE, value = 5.5, min = 0, max = 50, step = 0.5, unit = "mm", help = "Height of left logo. Reduced if the logo is wider or higher than half the nametag."),
  in_logo_right_height = list(label = "Logo right height", slider = TRUE, value = 5.5, min = 0, max = 50, step = 0.5, unit = "mm", help = "Height of right logo. Reduced if the logo is wider or higher than half the nametag."),
  in_fontsize = list(label = "Font size", slider = TRUE, value = 16, min = 5, max = 30, step = 1, unit = "pt", help = "Base font size."),
  in_leading = list(label = "Line spacing", slider = TRUE, value = 0.5, min = 0.1, max = 1, step = 0.1, unit = "em", help = "Spacing between lines."),
  in_text_pos_x = list(label = "Text pos x", value = 0, min = -100, max = 100, step = 1, unit = "mm", help = "Horizontal text position."),
  in_text_pos_y = list(label = "Text pos y", value = 0, min = -100, max = 100, step = 1, unit = "mm", help = "Vertical text position."),
  in_nametag_width = list(label = "Nametag width", value = 90, min = 20, max = 500, step = 1, unit = "mm", help = "Width of a nametag."),
  in_nametag_height = list(label = "Nametag height", value = 55, min = 10, max = 500, step = 1, unit = "mm", help = "Height of a nametag. For folded nametags, the height after folding."),
  in_paper_width = list(label = "Paper width", value = 210, min = 20, max = 1000, step = 1, unit = "mm", help = "Width of the paper."),
  in_paper_height = list(label = "Paper height", value = 297, min = 20, max = 1000, step = 1, unit = "mm", help = "Height of the paper."),
  in_inset = list(label = "Inset", value = 0.3, min = 0, max = 5, step = 0.1, unit = "em", help = "Distance between content and nametag edges, relative to the font size."),
  in_icon_size = list(label = "Flag size", value = 4.5, min = 0, max = 50, step = 0.1, unit = "mm", help = "Height of the country flag.")
)

# paper width and height in mm
paper_sizes <- list(
  "A4" = c(210, 297),
  "A3" = c(297, 420),
  "A5" = c(148, 210),
  "Letter" = c(215.9, 279.4),
  "Legal" = c(215.9, 355.6)
)

# back side of a folded nametag
fold_options <- c("None" = "none", "Blank" = "blank", "Mirrored" = "mirrored")

# input for a numeric setting
fn_number_input <- function(id, ...) {
  x <- number_settings[[id]]
  label <- paste0(x$label, " (", x$unit, ")")
  tooltip(
    if (isTRUE(x$slider)) {
      sliderInput(id, label = label, value = x$value, min = x$min, max = x$max, step = x$step, width = "100%")
    } else {
      numericInput(id, label = label, value = x$value, min = x$min, max = x$max, step = x$step)
    },
    paste0(x$help, " Value between ", x$min, " and ", x$max, " ", x$unit, "."),
    ...
  )
}

# value of a numeric setting, stops if it is outside the limits
fn_number <- function(input, id) {
  x <- number_settings[[id]]
  value <- input[[id]]
  valid <- is.numeric(value) && length(value) == 1 && is.finite(value) && value >= x$min && value <= x$max
  if (!valid) validate(paste0(x$label, " must be a number between ", x$min, " and ", x$max, "."))
  value
}

# number with a unit
fn_size <- function(value, unit) {
  paste0(format(value, scientific = FALSE, trim = TRUE, digits = 6), unit)
}

# hexadecimal color
fn_is_color <- function(x) {
  grepl("^#([0-9a-fA-F]{3,4}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$", x)
}

# font that comes with the app
default_font <- "Lato"

# fonts on Google Fonts for writing systems and symbols that the default font does not have
script_fonts <- c(
  "Noto Sans Arabic" = "\\p{Arabic}",
  "Noto Sans Hebrew" = "\\p{Hebrew}",
  "Noto Sans Armenian" = "\\p{Armenian}",
  "Noto Sans Georgian" = "\\p{Georgian}",
  "Noto Sans Ethiopic" = "\\p{Ethiopic}",
  "Noto Sans Devanagari" = "\\p{Devanagari}",
  "Noto Sans Bengali" = "\\p{Bengali}",
  "Noto Sans Gurmukhi" = "\\p{Gurmukhi}",
  "Noto Sans Gujarati" = "\\p{Gujarati}",
  "Noto Sans Oriya" = "\\p{Oriya}",
  "Noto Sans Tamil" = "\\p{Tamil}",
  "Noto Sans Telugu" = "\\p{Telugu}",
  "Noto Sans Kannada" = "\\p{Kannada}",
  "Noto Sans Malayalam" = "\\p{Malayalam}",
  "Noto Sans Sinhala" = "\\p{Sinhala}",
  "Noto Sans Thai" = "\\p{Thai}",
  "Noto Sans Lao" = "\\p{Lao}",
  "Noto Sans Khmer" = "\\p{Khmer}",
  "Noto Sans Myanmar" = "\\p{Myanmar}",
  "Noto Serif Tibetan" = "\\p{Tibetan}",
  "Noto Sans JP" = "[\\p{Hiragana}\\p{Katakana}]",
  "Noto Sans KR" = "\\p{Hangul}",
  "Noto Sans SC" = "[\\p{Han}\\p{Bopomofo}\\x{3000}-\\x{303F}\\x{FF00}-\\x{FFEF}]",
  "Noto Emoji" = "[\\x{2600}-\\x{27BF}\\x{1F000}-\\x{1FAFF}]",
  "Noto Sans Symbols 2" = "(?![\\x{25A1}\\x{25AA}\\x{25AB}\\x{25CA}-\\x{25CF}\\x{25E6}])[\\x{2300}-\\x{23FF}\\x{25A0}-\\x{27BF}\\x{2B00}-\\x{2BFF}]",
  "Noto Sans Symbols" = "[\\x{2160}-\\x{2182}]",
  "Noto Sans Math" = "(?![\\x{2202}\\x{220F}\\x{2211}\\x{2212}\\x{2215}\\x{2219}\\x{221A}\\x{221E}\\x{222B}\\x{2248}\\x{2260}\\x{2261}\\x{2264}\\x{2265}])[\\x{219A}-\\x{22FF}\\x{27C0}-\\x{2AFF}\\x{1D400}-\\x{1D7FF}]"
)

# Lines of a text that have other characters than ASCII
# x Text, or a list of texts
fn_special_lines <- function(x) {
  x <- enc2utf8(as.character(unlist(x)))
  x <- unlist(strsplit(x[!is.na(x) & validUTF8(x)], "\n", fixed = TRUE))
  x[grepl("[^\\x01-\\x7F]", x, perl = TRUE)]
}

# Fonts for the writing systems and symbols in a text
# The text is only checked here and is not sent to Google Fonts.
# x Text, or a list of texts
# Names of fonts on Google Fonts, empty if the default font is enough
fn_script_fonts <- function(x) {
  x <- fn_special_lines(x)
  if (length(x) == 0) return(character())
  found <- vapply(script_fonts, function(pattern) grepl(pattern, x, perl = TRUE), logical(length(x)))
  found <- matrix(found, nrow = length(x), dimnames = list(NULL, names(script_fonts)))
  # the fonts for Japanese and Korean also have the Chinese characters used in those languages
  found[, "Noto Sans SC"] <- found[, "Noto Sans SC"] & !found[, "Noto Sans JP"] & !found[, "Noto Sans KR"]
  names(script_fonts)[colSums(found) > 0]
}

# largest size of an uploaded image in MB
image_limit <- 1

# image type from the content of a file, NA if it is not supported
fn_image_type <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  starts_with <- function(x) length(bytes) >= length(x) && identical(bytes[seq_along(x)], as.raw(x))
  if (starts_with(c(0x89, 0x50, 0x4e, 0x47))) return("png")
  if (starts_with(c(0xff, 0xd8, 0xff))) return("jpg")
  if (starts_with(c(0x47, 0x49, 0x46, 0x38))) return("gif")
  # svg is text, the root element can come after a declaration and comments
  if (!any(bytes == 0) && grepl("<svg[[:space:]/>]", rawToChar(bytes), useBytes = TRUE)) return("svg")
  NA_character_
}

# validate image input
fn_validate_im <- function(x) {
  if ((x$size / 1024 / 1024) > image_limit) {
    return(paste0("Image must not be larger than ", image_limit, " MB."))
  }
  if (is.na(fn_image_type(x$datapath))) return("Image must be a valid PNG, JPEG, GIF or SVG file.")
}

# copy an uploaded image to the working directory, returns its path
# label is the name of the image in messages
fn_upload <- function(x, name, wd, label = "image") {
  if (!is.data.frame(x)) validate(paste0("Upload a ", label, "."))
  validate(fn_validate_im(x))
  file <- paste0(name, ".", fn_image_type(x$datapath))
  file.copy(x$datapath, file.path(wd, file), overwrite = TRUE)
  list(path = file)
}

# copy the files needed to render nametags
copy_dirs <- function(path) {
  file.copy(c("_extensions", "fonts", "www", "preview.qmd"), path, recursive = TRUE)
}

# country data
# data from https://github.com/datasets/country-list/blob/main/data.csv
# flags from https://github.com/HatScripts/circle-flags
cou <- readr::read_csv("country.csv", locale = locale(encoding = "UTF-8"))
cou$path <- paste0("www/flags/", cou$code, ".svg")

# set defaults -----------------------------------------------------------------

# get vector of images in a folder, the first is no image
get_images <- function(path) {
  images <- c("", list.files(path, pattern = "\\.(png|jpe?g|gif|svg)$", ignore.case = TRUE, full.names = TRUE))
  names(images) <- c("none", tools::file_path_sans_ext(basename(images[-1])))
  return(images)
}

get_logos <- function() get_images("www/logos")
get_backgrounds <- function() get_images("www/backgrounds")

# return path and name of a selected image, only images from the app are allowed
fn_select_image <- function(x, images) {
  i <- match(x, images[-1]) + 1
  if (length(i) == 1 && !is.na(i)) list(path = images[[i]], alt = names(images)[i])
}

# input to select an image from a list with small previews
fn_image_picker <- function(id, label, images) {
  content <- sprintf(
    "<img class='image-picker-outer' src='%s'><div class='image-picker-inner'>%s</div></img>",
    sub("www/", "", images), names(images)
  )
  shinyWidgets::pickerInput(id, label, choices = images, choicesOpt = list(content = content), selected = 1, multiple = FALSE)
}

# largest number of rows in the input
max_rows <- 200L

# columns used from the input
line_keys <- paste0("line", 1:5)
data_keys <- c(line_keys, "logo-left", "logo-right", "bg-image", "text-color")

# read delimited text from a file or a string
fn_read <- function(x, format) {
  delim <- switch(format, tsv = "\t", csv = ",", csv2 = ";")
  dfr <- tryCatch(
    suppressWarnings(readr::read_delim(
      x, delim = delim, locale = readr::locale(encoding = "UTF-8"), col_types = readr::cols(.default = "c"),
      na = "", trim_ws = TRUE, name_repair = "minimal", progress = FALSE, n_max = max_rows + 1L
    )),
    error = function(e) NULL
  )
  if (is.null(dfr)) validate("The data could not be read. The first row must contain column names.")
  if (nrow(dfr) > max_rows) validate(paste0("The data has too many rows. The maximum is ", max_rows, "."))
  if (!all(validUTF8(c(names(dfr), unlist(dfr))))) validate("The data could not be read. Use UTF-8 encoding.")
  dfr
}

# check and clean the input, returns a data frame of nametags and what was ignored
# country codes in line5 are replaced with a name and a flag
fn_prepare <- function(dfr) {
  uneven <- length(unique(readr::problems(dfr)$row))
  labels <- names(dfr)
  names(dfr) <- tolower(gsub("[[:space:]]+", "", labels))
  if (!any(line_keys %in% names(dfr))) {
    validate("No columns named line1 to line5 were found. Check the first row and the file format.")
  }
  known <- names(dfr) %in% data_keys
  repeated <- unique(names(dfr)[known & duplicated(names(dfr))])
  if (length(repeated) > 0) {
    validate(paste0("Column names must be unique: ", paste(repeated, collapse = ", "), "."))
  }

  dfr <- as.data.frame(dfr[known])
  dfr[] <- lapply(dfr, function(x) ifelse(is.na(x), "", trimws(gsub("[[:space:]]+", " ", x))))
  # rows that only have settings are also empty
  empty <- rowSums(dfr[names(dfr) %in% line_keys] != "") == 0
  dfr <- dfr[!empty, , drop = FALSE]
  if (nrow(dfr) == 0) validate("The data has no nametags. Add at least one row below the column names.")

  # logos are selected by name
  for (key in intersect(c("logo-left", "logo-right"), names(dfr))) {
    x <- tolower(dfr[[key]])
    unknown <- setdiff(x, c(names(get_logos()), ""))
    if (length(unknown) > 0) {
      validate(paste0("Unknown name in column ", key, ": ", paste(unknown, collapse = ", "), "."))
    }
    dfr[[key]] <- x
  }

  # an uploaded background can only be removed
  if ("bg-image" %in% names(dfr)) {
    x <- tolower(dfr[["bg-image"]])
    unknown <- setdiff(x, c("none", ""))
    if (length(unknown) > 0) {
      validate(paste0("Unknown value in column bg-image: ", paste(unknown, collapse = ", "), ". Use none or leave it empty."))
    }
    dfr[["bg-image"]] <- x
  }

  if ("text-color" %in% names(dfr)) {
    x <- dfr[["text-color"]]
    invalid <- unique(x[x != "" & !fn_is_color(x)])
    if (length(invalid) > 0) {
      validate(paste0("Not a hexadecimal color in column text-color: ", paste(invalid, collapse = ", "), "."))
    }
  }

  # add flag icon if line5 is a valid country code
  if ("line5" %in% names(dfr)) {
    i <- match(tolower(dfr$line5), cou$code)
    dfr$icon <- ifelse(is.na(i), "", cou$path[i])
    dfr$line5 <- ifelse(is.na(i), dfr$line5, cou$name[i])
  }

  list(data = dfr, unknown = labels[!known], empty = sum(empty), uneven = uneven)
}

# typst code that prints text exactly as written
# other characters are escaped, so that text is not run as markdown, typst or quarto shortcodes
fn_typst <- function(x) {
  vapply(x, function(text) {
    letters <- strsplit(gsub("[[:cntrl:]]", "", text), "")[[1]]
    special <- !grepl("^[A-Za-z0-9 ]$", letters, perl = TRUE)
    letters[special] <- sprintf("\\u{%x}", vapply(letters[special], utf8ToInt, integer(1)))
    paste0("`#\"", paste(letters, collapse = ""), "\"`{=typst}")
  }, character(1), USE.NAMES = FALSE)
}

# convert prepared data to a list of nametags
fn_info <- function(dfr) {
  logos <- get_logos()
  for (key in intersect(line_keys, names(dfr))) {
    dfr[[key]] <- ifelse(dfr[[key]] == "", "", fn_typst(dfr[[key]]))
  }
  lapply(seq_len(nrow(dfr)), function(i) {
    row <- lapply(dfr, function(column) column[[i]])
    row <- row[row != ""]
    # quarto removes repeated items of a list, so that identical nametags need a number
    row$id <- i
    # images have alternative text
    for (key in intersect(c("logo-left", "logo-right"), names(row))) {
      if (row[[key]] != "none") row[[key]] <- fn_select_image(logos[[row[[key]]]], logos)
    }
    if (!is.null(row$icon)) {
      row$icon <- list(path = row$icon, alt = paste("Flag of", cou$name[match(row$icon, cou$path)]))
    }
    row
  })
}

# check if a font was neither installed nor downloaded, as reported by the extension
fn_font_missing <- function(wd) {
  log <- file.path(wd, "preview.log")
  x <- if (file.exists(log)) readLines(log, warn = FALSE, encoding = "UTF-8") else character()
  any(grepl("was not downloaded from Google Fonts", x, fixed = TRUE))
}

# Keep the browser from filling in the inputs
#
# After a refresh, some browsers put old values back by the position of an input in the page. The
# values can then end up in other inputs, also from another app that had the same address.
# ui The user interface
fn_autocomplete_off <- function(ui) {
  query <- htmltools::tagQuery(ui)
  for (tag in c("input", "select", "textarea")) query$find(tag)$addAttrs(autocomplete = "off")
  # the language of the page is an attribute, which the query does not keep
  structure(query$allTags(), lang = attr(ui, "lang", exact = TRUE))
}
