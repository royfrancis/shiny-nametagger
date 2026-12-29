## shiny-nametagger: A Shiny app to create nametags for clip-on badges
## Roy Francis

library(shiny)
library(bslib)
library(quarto)
library(markdown)
library(colourpicker)
library(shinyWidgets)
library(readr)

Sys.setlocale("LC_ALL", "en_US.UTF-8")
source("functions.r")
# temporary files are also deleted when the app is killed
fn_clean_after_exit(tempdir())

image_url <- "https://raw.githubusercontent.com/royfrancis/shiny-nametagger/HEAD/www/seo.png"
default_data <- "line1,line2\nJohn Döe,Uppsala University\nMary Jane,Stockholm University"
image_types <- c("image/png", "image/jpeg", "image/gif", "image/svg+xml")

# all sessions keep their files here, removed when the app exits
app_dir <- tempfile("nametagger-")
onStop(function() unlink(app_dir, recursive = TRUE))

# the input is created once, since the list is long. Shiny warns about long lists.
fonts <- c(default_font, readLines("google-fonts.txt"))
input_font <- suppressWarnings(selectizeInput(
  "in_font", "Font", choices = fonts, selected = default_font, width = "100%",
  options = list(maxOptions = length(fonts))
))

## ui --------------------------------------------------------------------------

ui <- page_fluid(
  title = "NBIS Nametagger",
  theme = bs_theme(
    preset = "zephyr", primary = "#A7C947",
    # the font is in www/fonts, so that the page does not need to load it from Google Fonts
    base_font = font_collection("Geist", "system-ui", "sans-serif"), "web-font-path" = "false"
  ),
  tags$head(
    tags$meta(property = "og:title", content = "NBIS Nametagger"),
    tags$meta(property = "og:description", content = "Generate Nametags for Clip-On Badges"),
    tags$meta(property = "og:image", content = image_url),
    tags$link(rel = "icon", type = "image/png", href = "favicon.png"),
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),
  lang = "en",
  card(
    class = "app-card",
    full_screen = TRUE,
    card_header(
      class = "app-card-header",
      tags$div(
        class = "app-header",
        span(tags$img(src = "logos/nbis.svg", style = "height:18px;"), style = "vertical-align:top;display:inline-block;"),
        span(tags$h5("•", style = "margin:0px;margin-left:6px;margin-right:6px;"), style = "vertical-align:top;display:inline-block;"),
        span(tags$h5("Nametagger", style = "margin:0px;"), style = "vertical-align:middle;display:inline-block;")
      )
    ),
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        accordion(
          open = "Standard input",
          accordion_panel("Standard input",
            icon = icon("sliders", class = "fa-fw"),
            layout_columns(
              selectInput("in_input", "Input method",
                choices = c("Upload file", "Paste text"),
                selected = "Paste text", multiple = FALSE
              ),
              tooltip(
                selectInput("in_data_format", "File format", choices = c("tsv", "csv", "csv2"), selected = "csv", multiple = FALSE),
                "Set delimiter. tsv: tab separated values (copy-paste from spreadsheet), csv: comma separated values, csv2: semicolon separated values",
                placement = "top"
              )
            ),
            uiOutput("ui_input"),
            uiOutput("ui_data_count"),
            uiOutput("ui_data_status"),
            layout_columns(
              selectInput("in_logo_left_option", "Logo left", choices = c("Select", "Upload"), selected = "Select"),
              selectInput("in_logo_right_option", "Logo right", choices = c("Select", "Upload"), selected = "Select")
            ),
            layout_columns(
              uiOutput("ui_logo_left"),
              uiOutput("ui_logo_right")
            ),
            fn_number_input("in_logo_left_height", placement = "right"),
            fn_number_input("in_logo_right_height", placement = "right")
          ),
          accordion_panel("Styling",
            icon = icon("palette", class = "fa-fw"),
            layout_columns(
              selectInput("in_background_option", "Background", choices = c("Select", "Upload"), selected = "Select"),
              uiOutput("ui_background")
            ),
            tooltip(
              input_font,
              "Type to search all Google fonts. Letters that a font does not have are taken from another font.",
              placement = "right"
            ),
            fn_number_input("in_fontsize", placement = "right"),
            fn_number_input("in_leading", placement = "right"),
            layout_columns(
              fn_number_input("in_text_pos_x"),
              fn_number_input("in_text_pos_y")
            ),
            layout_columns(
              tooltip(
                colourInput("in_color_text", "Text color", "#2e4053"),
                "Color for all text. A hexadecimal value."
              ),
              tooltip(
                colourInput("in_color_trim", "Trim color", "#aeb6bf"),
                "Color for dashed trim line. A hexadecimal value."
              )
            ),
            checkboxInput("in_trim", "Show trim lines", value = TRUE)
          ),
          accordion_panel("Size and folding",
            icon = icon("ruler-combined", class = "fa-fw"),
            layout_columns(
              fn_number_input("in_nametag_width"),
              fn_number_input("in_nametag_height")
            ),
            tooltip(
              selectInput("in_fold", "Folded nametag", choices = fold_options, selected = "none", width = "100%"),
              "Adds a back side above each nametag. Fold along the dotted line. Blank: the back side is empty. Mirrored: the back side is the same as the front side, and upright after folding.",
              placement = "right"
            ),
            selectInput("in_paper", "Paper size", choices = c(names(paper_sizes), "Custom"), selected = "A4", width = "100%"),
            conditionalPanel(
              "input.in_paper == 'Custom'",
              layout_columns(
                fn_number_input("in_paper_width"),
                fn_number_input("in_paper_height")
              )
            ),
            layout_columns(
              fn_number_input("in_inset"),
              fn_number_input("in_icon_size")
            )
          )
        ),
        popover(
          div(class = "help-note", HTML("<span><i class='fa fa-circle-info'></i></span><span style='margin-left:5px;'>Input guide</span>")),
          includeMarkdown("help.md"),
          title = "Input guide"
        ),
        # stays at the bottom while the inputs scroll
        div(
          class = "sidebar-actions",
          tooltip(
            input_task_button("btn_run", "Update", label_busy = "Creating preview ...", class = "w-100"),
            "Preview the nametags",
            placement = "top"
          ),
          layout_columns(
            style = "margin-top:5px;",
            tooltip(actionButton("btn_reset", "Reset", class = "btn-warning w-100"), "Reset all inputs", placement = "bottom"),
            uiOutput("ui_download"),
            col_widths = c(4, 8)
          )
        )
      ),
      uiOutput("out_pdf", fill = TRUE)
    ),
    card_footer(
      class = "app-footer",
      div(
        class = "help-note",
        paste0(format(Sys.time(), "%Y"), " NBIS • Version: ", fn_version()),
        HTML("• <a href='https://github.com/royfrancis/shiny-nametagger' target='_blank'><i class='fab fa-github'></i></a> • <a href='mailto:roy.francis@nbis.se' target='_blank'><i class='fa fa-envelope'></i></a>")
      )
    )
  )
)
ui <- fn_autocomplete_off(ui)

## -----------------------------------------------------------------------------
## server ----------------------------------------------------------------------

server <- function(session, input, output) {
  ## content block -------------------------------------------------------------
  ## create private working directory, removed when the session ends

  wd <- fn_dir(app_dir)
  job <- new.env()
  cat(paste0("Working directory: ", wd, "\n"))
  session$onSessionEnded(function() {
    cat(paste0("Removing working directory: ", wd, " ...\n"))
    fn_render_stop(job)
    fn_remove_dir(wd)
  })
  copy_dirs(wd)

  # logo and background inputs are created again when this changes
  reset_n <- reactiveVal(0L)

  ## UI: ui_input --------------------------------------------------------------
  ## ui to select input type: upload or paste

  # text is kept when the input method is changed
  data_text <- reactiveVal(default_data)
  observeEvent(input$in_data, {
    if (is.character(input$in_data)) data_text(input$in_data)
  }, priority = 2)

  output$ui_input <- renderUI({
    if (input$in_input == "Upload file") {
      fileInput("in_data", sprintf("Upload a text file (max %d rows). Use UTF-8 encoding.", max_rows), multiple = FALSE)
    } else {
      div(
        tooltip(
          textAreaInput("in_data", sprintf("Data (max %d rows)", max_rows), value = isolate(data_text()), width = "100%", resize = "vertical", height = "100px"),
          "Input must contain columns named line1, line2 etc. Up to line5 is allowed. Use UTF-8 encoding.",
          placement = "right"
        )
      )
    }
  })

  ## UI: ui_logo_left, ui_logo_right -------------------------------------------
  ## ui to select or upload a logo

  fn_logo_ui <- function(id, option, position) {
    if (option == "Upload") {
      tooltip(
        fileInput(id, "Upload logo", multiple = FALSE, accept = image_types, width = "100%", placeholder = "Upload image"),
        paste0("A logo to display on the top ", position, ". PNG, JPG, GIF or SVG, up to ", image_limit, " MB."), placement = "right"
      )
    } else {
      fn_image_picker(id, "Select logo", get_logos())
    }
  }

  output$ui_logo_left <- renderUI({
    reset_n()
    fn_logo_ui("in_logo_left", input$in_logo_left_option, "left")
  })

  output$ui_logo_right <- renderUI({
    reset_n()
    fn_logo_ui("in_logo_right", input$in_logo_right_option, "right")
  })

  ## UI: ui_background ---------------------------------------------------------
  ## ui to select or upload a background image

  output$ui_background <- renderUI({
    reset_n()
    if (input$in_background_option == "Upload") {
      tooltip(
        fileInput("in_background", "Upload image", multiple = FALSE, accept = image_types, width = "100%", placeholder = "Upload image"),
        paste0("An image with the same proportions as the nametag. PNG, JPG, GIF or SVG, up to ", image_limit, " MB."),
        placement = "right"
      )
    } else {
      fn_image_picker("in_background", "Select image", get_backgrounds())
    }
  })

  # inputs in a closed section are also created again by reset
  for (id in c("ui_logo_left", "ui_logo_right", "ui_background")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  ## FN: fn_data ---------------------------------------------------------------
  ## function to get input data

  fn_data <- reactive({
    x <- input$in_data
    if (input$in_input == "Upload file") {
      validate(need(is.data.frame(x), "Upload a file."))
      x <- x$datapath
    } else {
      validate(need(is.character(x) && length(x) == 1 && nzchar(trimws(x)), "Paste text or upload a file."))
      x <- I(x)
    }
    fn_prepare(fn_read(x, input$in_data_format))
  })

  ## OUT: ui_data_count, ui_data_status ----------------------------------------
  ## show number of nametags, problems and ignored input

  output$ui_data_count <- renderUI({
    # problems are shown by ui_data_status
    x <- tryCatch(fn_data(), error = function(e) NULL)
    if (is.null(x)) return(NULL)
    n <- nrow(x$data)
    div(class = "help-note", sprintf("%d %s • max %d", n, if (n == 1) "nametag" else "nametags", max_rows))
  })

  output$ui_data_status <- renderUI({
    x <- fn_data()
    messages <- c(
      if (length(x$unknown) > 0) paste0("Ignored columns: ", paste(x$unknown, collapse = ", ")),
      if (x$empty > 0) paste0("Ignored rows without text: ", x$empty),
      if (x$uneven > 0) paste0("Rows with a different number of columns: ", x$uneven)
    )
    if (length(messages) > 0) div(class = "data-warning", lapply(messages, div))
  })

  ## FN: fn_vars ---------------------------------------------------------------
  ## function to get meta variables

  fn_vars <- reactive({
    v_info <- fn_info(fn_data()$data)

    v_font <- input$in_font
    validate(need(isTRUE(v_font %in% fonts), "The font is not in the list."))
    validate(need(fn_is_color(input$in_color_text) && fn_is_color(input$in_color_trim), "Colors must be hexadecimal values."))

    fn_logo <- function(x, option, name) {
      if (option == "Upload") fn_upload(x, name, wd, "logo") else fn_select_image(x, get_logos())
    }

    # sizes in mm
    fold <- input$in_fold %in% setdiff(fold_options, "none")
    nametag_width <- fn_number(input, "in_nametag_width")
    nametag_height <- fn_number(input, "in_nametag_height")
    paper <- paper_sizes[[input$in_paper]]
    if (is.null(paper)) paper <- c(fn_number(input, "in_paper_width"), fn_number(input, "in_paper_height"))
    validate(
      need(nametag_width <= paper[1], "The nametag is wider than the paper."),
      need(nametag_height * (1 + fold) <= paper[2], if (fold) "Both sides of the folded nametag are higher than the paper." else "The nametag is higher than the paper.")
    )

    fn_setting <- function(id) fn_size(fn_number(input, id), number_settings[[id]]$unit)

    list(
      info = v_info,
      "bg-image" = if (input$in_background_option == "Upload") fn_upload(input$in_background, "bg-upload", wd, "background image") else fn_select_image(input$in_background, get_backgrounds()),
      "logo-left" = fn_logo(input$in_logo_left, input$in_logo_left_option, "left-logo-upload"),
      "logo-right" = fn_logo(input$in_logo_right, input$in_logo_right_option, "right-logo-upload"),
      "logo-left-height" = fn_setting("in_logo_left_height"),
      "logo-right-height" = fn_setting("in_logo_right_height"),
      # letters that a font does not have are taken from the next one
      font = as.list(unique(c(v_font, default_font, fn_script_fonts(fn_data()$data)))),
      "font-size" = fn_setting("in_fontsize"),
      leading = fn_setting("in_leading"),
      "text-color" = input$in_color_text,
      "trim-color" = if (input$in_trim) input$in_color_trim else "none",
      "text-pos-x" = fn_setting("in_text_pos_x"),
      "text-pos-y" = fn_setting("in_text_pos_y"),
      "nametag-width" = fn_size(nametag_width, "mm"),
      "nametag-height" = fn_size(nametag_height, "mm"),
      "paper-width" = fn_size(paper[1], "mm"),
      "paper-height" = fn_size(paper[2], "mm"),
      inset = fn_setting("in_inset"),
      "icon-size" = fn_setting("in_icon_size"),
      fold = if (fold) input$in_fold else "none",
      version = fn_version()
    )
  })

  ## OBS: btn_run --------------------------------------------------------------
  ## the pdf is created in the background, so that other sessions are not blocked

  # the pdf or the error of the last run, and the number of the reset it belongs to
  store <- reactiveValues(result = NULL, run = 0L, reset = 0L)

  task_pdf <- ExtendedTask$new(function(vars) {
    fn_render(wd, vars, job)
  })
  bind_task_button(task_pdf, "btn_run")

  observeEvent(input$btn_run, {
    # the last preview is kept when an input is not valid
    vars <- tryCatch(fn_vars(), validation = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 8)
      NULL
    })
    req(vars)
    store$run <- store$run + 1L
    store$reset <- reset_n()
    task_pdf$invoke(vars)
  })

  observeEvent(task_pdf$status(), {
    if (!task_pdf$status() %in% c("success", "error")) return()
    # a result that is ready after a reset is not used
    if (store$reset != reset_n()) return()
    store$result <- tryCatch(
      list(path = task_pdf$result(), run = store$run),
      error = function(e) list(error = conditionMessage(e), run = store$run)
    )
    path <- store$result$path
    if (is.null(path)) return()
    missing <- fn_missing_characters(wd)
    if (!is.null(missing)) {
      showNotification(paste0("These characters are not in the font and can be printed as boxes: ", missing, ". Try another font."), type = "warning", duration = 10)
    }
    if (fn_font_missing(wd)) {
      showNotification("A font could not be downloaded from Google Fonts. Another font is used, and some letters can be printed as boxes.", type = "warning", duration = 10)
    }
  }, ignoreInit = TRUE)

  ## OUT: out_pdf --------------------------------------------------------------
  ## show pdf, the url is only valid for this session

  fn_pdf_url <- function(path) {
    session$registerDataObj("nametag", path, function(data, req) {
      if (!file.exists(data)) {
        return(httpResponse(404, "text/plain", "Not found"))
      }
      httpResponse(200, "application/pdf", readBin(data, "raw", file.size(data)), list("Cache-Control" = "no-store"))
    })
  }

  output$out_pdf <- renderUI({
    res <- store$result
    if (is.null(res)) return(div(p("Click 'Update' to generate preview.")))
    if (!is.null(res$error)) stop(safeError(res$error))
    tags$iframe(class = "html-fill-item", src = fn_pdf_url(res$path), height = "100%", width = "100%")
  })

  ## DHL: btn_download ---------------------------------------------------------
  ## the button is only active when a pdf is available

  output$ui_download <- renderUI({
    if (!is.null(store$result$path) && task_pdf$status() != "running") {
      downloadButton("btn_download", "Download", style = "width:100%;")
    } else {
      tags$button(class = "btn btn-default", type = "button", disabled = NA, style = "width:100%;", icon("download"), "Download")
    }
  })

  output$btn_download <- downloadHandler(
    filename = "nametag.pdf",
    content = function(file) {
      file.copy(store$result$path, file, overwrite = TRUE)
    }
  )

  ## OBS: btn_reset ------------------------------------------------------------
  ## observer for reset, asks first since all inputs are replaced

  observeEvent(input$btn_reset, {
    showModal(modalDialog(
      title = "Reset all inputs?",
      "All inputs go back to their defaults. Uploaded images and the preview are cleared.",
      footer = tagList(modalButton("Cancel"), actionButton("btn_reset_confirm", "Reset", class = "btn-warning")),
      size = "s"
    ))
  })

  observeEvent(input$btn_reset_confirm, {
    removeModal()
    data_text(default_data)
    updateSelectInput(session, "in_input", selected = "Paste text")
    updateSelectInput(session, "in_data_format", selected = "csv")
    updateTextAreaInput(session, "in_data", value = default_data)
    updateSelectInput(session, "in_logo_left_option", selected = "Select")
    updateSelectInput(session, "in_logo_right_option", selected = "Select")
    updateSelectInput(session, "in_background_option", selected = "Select")
    updateSelectizeInput(session, "in_font", selected = default_font)
    updateColourInput(session, "in_color_text", value = "#2e4053")
    updateColourInput(session, "in_color_trim", value = "#aeb6bf")
    updateCheckboxInput(session, "in_trim", value = TRUE)
    updateSelectInput(session, "in_fold", selected = "none")
    updateSelectInput(session, "in_paper", selected = "A4")
    for (id in names(number_settings)) {
      x <- number_settings[[id]]
      if (isTRUE(x$slider)) updateSliderInput(session, id, value = x$value) else updateNumericInput(session, id, value = x$value)
    }
    store$result <- NULL
    reset_n(reset_n() + 1L)
  })
}

## launch ----------------------------------------------------------------------

shinyApp(ui = ui, server = server)
