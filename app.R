# Danish residence permit queue tracker
#
# A user-data-driven Shiny shell: people upload (or type in) their own
# survey answers, the app validates them against a fixed schema and
# visualises waiting times. Nothing is stored on the server; data lives only
# in the browser session and can be downloaded again as CSV.
#
# Run: shiny::runApp()   (files in R/ are sourced automatically)

library(shiny)
library(bslib)
library(ggplot2)
library(DT)

TRANSLATIONS <- load_translations(file.path("i18n", "translations.csv"))
ALIASES <- build_aliases(TRANSLATIONS)

# Last Week in Denmark brand (https://lwid.dk): red, teal, near-black text.
# Fonts (Inter, Merriweather, Roboto Condensed) are self-hosted by the
# showcase site in /shared/v1/brand.css; without it, system fonts are used.
LWID <- list(red = "#c42130", red_dark = "#9f1a27", teal = "#00758b", ink = "#111111",
             grey = "#595959", amber = "#e8a317")
BRAND_CSS <- "/shared/v1/brand.css"
PRIMARY <- LWID$red
DECISION_COLORS <- c(yes = LWID$teal, no = LWID$red, waiting = LWID$amber)
DECISION_SHAPES <- c(yes = 16, no = 4, waiting = 1)
# Older application periods in light teal, recent ones in red.
cohort_palette <- grDevices::colorRampPalette(c("#8cc3cf", LWID$teal, "#3a3a3a", LWID$red))
# Keep in sync with CHANGELOG.md when releasing.
APP_VERSION <- "0.2.0"
CHANGELOG_URL <- "https://github.com/Last-Week-in-Denmark/denmark-permit-shiny-utility/blob/main/CHANGELOG.md"
VAN66P_URL <- "https://www.statbank.dk/VAN66P"
# Newsletter article (Turkish) explaining the permanent residence survey.
SURVEY_ARTICLE_URL <- "https://trlastweekdk.substack.com/p/zor-bir-ksn-bas?open=false#%C2%A7ekipten"

theme_app <- function() {
  theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
          text = element_text(colour = LWID$ink), axis.text = element_text(colour = LWID$grey))
}

lwid_theme <- function() {
  bs_theme(
    version = 5,
    primary = LWID$red, secondary = LWID$grey, info = LWID$teal, success = LWID$teal,
    danger = LWID$red, warning = LWID$amber,
    fg = LWID$ink, bg = "#ffffff",
    base_font = font_collection("Inter", "system-ui", "-apple-system", "Segoe UI", "Roboto", "Arial", "sans-serif"),
    heading_font = font_collection("Merriweather", "Georgia", "serif"),
    "headings-font-weight" = 400,
    "border-radius" = "6px",
    "link-color" = LWID$red
  ) |>
    bs_add_variables("lwid-label-font" = "'Roboto Condensed', 'Arial Narrow', 'Inter', sans-serif") |>
    bs_add_rules(LWID_SCSS)
}

# Elements styled like lwid.dk: uppercase condensed section labels with a
# red rule, teal secondary buttons, dark rounded tags.
LWID_SCSS <- "
.card > .card-header {
  font-family: $lwid-label-font; font-weight: 700; text-transform: uppercase;
  letter-spacing: .02em; font-size: .95rem; color: $primary;
  background: #fff; border-bottom: 2px solid $primary;
}
.card > .card-header .form-select, .card > .card-header select, .card > .card-header .selectize-input, .card > .card-header .selectize-dropdown { text-transform: none; font-family: $font-family-base; font-weight: 400; }
.bslib-value-box.default .value-box-showcase i, .bslib-value-box.default .value-box-showcase svg {
  background-image: none !important; -webkit-text-fill-color: $info; color: $info; fill: $info;
}
.card > .card-header .badge { font-family: $font-family-base; text-transform: none; letter-spacing: 0; }
.nav-underline .nav-link, .navset-card-underline .nav-link {
  font-family: $lwid-label-font; font-weight: 700; text-transform: uppercase; font-size: .9rem;
  color: #444;
}
.nav-underline .nav-link.active, .nav-underline .nav-link:hover { color: $primary; border-bottom-color: $primary; }
.btn-default:not(.btn-outline-danger) { color: $info; border-color: $info; background: #fff; font-weight: 600; }
.btn-default:not(.btn-outline-danger):hover, .btn-default:not(.btn-outline-danger):focus {
  color: #fff; background: $info; border-color: $info;
}
.btn-outline-danger { color: $primary; border-color: $primary; background: #fff; font-weight: 600; }
.btn-outline-danger:hover { color: #fff; background: $primary; }
.bslib-sidebar-layout > .sidebar h5 {
  font-family: $lwid-label-font; font-weight: 700; text-transform: uppercase; color: $primary;
  border-bottom: 2px solid $primary; padding-bottom: .35rem;
}
.app-title { font-family: $headings-font-family; color: $body-color; }
.text-bg-light.border { background: #3a3a3a !important; color: #fff !important; border-color: #3a3a3a !important; }
.bslib-value-box .value-box-value { font-size: 1.6rem; }
.status-msg { font-size: .85rem; }
"

dt_language <- function(t) {
  list(
    search = t("dt_search"), lengthMenu = t("dt_length"), info = t("dt_info"),
    infoEmpty = t("dt_info_empty"), infoFiltered = t("dt_filtered"),
    emptyTable = t("dt_empty"), zeroRecords = t("dt_zero"),
    paginate = list(previous = t("dt_previous"), `next` = t("dt_next"))
  )
}

ui <- function(req) {
  page_fluid(
    theme = lwid_theme(),
    title = "Permit queue tracker",
    tags$head(tags$link(rel = "stylesheet", href = BRAND_CSS)),
    uiOutput("page"),
    tags$script(HTML(LWID_NAV_JS)),
    tags$script(HTML(DOWNLOAD_JS))
  )
}

# Shiny download buttons open their URL in a new tab (target=_blank). Under
# Shinylive the R session lives inside this page, so a new tab cannot reach it
# and nothing is downloaded. Fetch the file from within the page instead and
# save it via a temporary blob link. Works the same with a normal Shiny server.
DOWNLOAD_JS <- "
document.addEventListener('click', function (ev) {
  var a = ev.target.closest ? ev.target.closest('a.shiny-download-link') : null;
  if (!a || a.classList.contains('disabled') || !window.fetch) return;
  ev.preventDefault();
  ev.stopPropagation();
  fetch(a.href, { credentials: 'same-origin' }).then(function (r) {
    if (!r.ok) throw new Error('HTTP ' + r.status);
    var cd = r.headers.get('content-disposition') || '';
    var m = /filename\\*=UTF-8''([^;]+)|filename=\"?([^\";]+)\"?/i.exec(cd);
    var name = m ? decodeURIComponent(m[1] || m[2]) : (a.getAttribute('download') || 'download');
    return r.blob().then(function (blob) {
      var url = URL.createObjectURL(blob);
      var tmp = document.createElement('a');
      tmp.href = url;
      tmp.download = name;
      tmp.style.display = 'none';
      document.body.appendChild(tmp);
      tmp.click();
      tmp.remove();
      setTimeout(function () { URL.revokeObjectURL(url); }, 30000);
    });
  }).catch(function (e) {
    console.error('Download failed', e);
    window.open(a.href, '_blank');
  });
}, true);
"

# Bridge to the shared Last Week in Denmark nav bar (/shared/v1/nav.js).
# Under Shinylive the app runs in an iframe, so look at the parent page too.
LWID_NAV_JS <- "
(function () {
  function pages() {
    var w = [window];
    try { if (window.parent && window.parent !== window && window.parent.location.href) w.push(window.parent); } catch (e) {}
    return w;
  }
  $(document).on('shiny:connected', function () {
    var ps = pages();
    for (var i = ps.length - 1; i >= 0; i--) {
      try {
        var l = new URLSearchParams(ps[i].location.search).get('lang');
        if (l) { Shiny.setInputValue('url_lang', l); break; }
      } catch (e) {}
    }
  });
  Shiny.addCustomMessageHandler('lwid-lang', function (lang) {
    document.documentElement.lang = lang;
    pages().forEach(function (w) {
      try { if (w.LWID_NAV) w.LWID_NAV.setLang(lang); } catch (e) {}
    });
    try {
      var top = pages().pop();
      var u = new URL(top.location.href);
      if (u.searchParams.get('lang') !== lang) {
        u.searchParams.set('lang', lang);
        top.history.replaceState(top.history.state, '', u.toString());
      }
    } catch (e) {}
  });
})();
"

server <- function(input, output, session) {
  # ---- Language --------------------------------------------------------------
  lang <- reactiveVal("en")
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)
    if (!is.null(q$lang) && q$lang %in% LANGUAGES) lang(q$lang)
  }, once = TRUE)
  observeEvent(input$url_lang, {
    if (input$url_lang %in% LANGUAGES) lang(input$url_lang)
  }, once = TRUE)
  observeEvent(input$lang, {
    if (!identical(input$lang, lang())) lang(input$lang)
  })
  observe(session$sendCustomMessage("lwid-lang", lang()))
  tr <- reactive(make_translator(TRANSLATIONS, lang()))

  # ---- Data state -----------------------------------------------------------
  records <- reactiveVal(empty_records())
  data_status <- reactiveVal(NULL) # list(type, msgs = list(list(key, args)))
  add_status <- reactiveVal(NULL)

  set_status <- function(rv, type, ...) rv(list(type = type, msgs = list(...)))
  msg <- function(key, ...) list(key = key, args = list(...))

  observeEvent(input$upload, {
    f <- input$upload
    raw <- tryCatch(read_permit_file(f$datapath, f$name), error = function(e) e)
    if (inherits(raw, "error")) {
      return(set_status(data_status, "danger", msg("msg_read_error", error = conditionMessage(raw))))
    }
    mapped <- map_columns(raw, ALIASES)
    if (length(mapped$missing)) {
      return(set_status(data_status, "danger",
                        msg("msg_missing_columns", columns = mapped$missing),
                        msg("msg_see_about")))
    }
    if (!nrow(mapped$data)) return(set_status(data_status, "warning", msg("msg_empty_file")))
    records(if (isTRUE(input$append)) rbind(records(), mapped$data) else mapped$data)
    msgs <- list(msg("msg_loaded", n = nrow(mapped$data), file = f$name))
    if (length(mapped$ignored)) msgs <- c(msgs, list(msg("msg_ignored_columns", columns = mapped$ignored)))

    # Tell the user how the upload went and point them to Data & issues:
    # prominently (sticky pop-up) when rows were excluded, lightly otherwise.
    cnt <- issue_counts(clean_records(records(), ALIASES, day_first = date_day_first())$issues)
    t <- tr()
    if (cnt$error_rows > 0) {
      type <- "danger"
      summary <- msg("msg_upload_errors", errors = cnt$error_rows, warnings = cnt$warnings)
      notify <- "error"
    } else if (cnt$warnings > 0) {
      type <- "warning"
      summary <- msg("msg_upload_warnings", warnings = cnt$warnings)
      notify <- "warning"
    } else {
      type <- "success"
      summary <- msg("msg_upload_ok")
      notify <- "message"
    }
    msgs <- c(msgs, list(summary))
    rv_status <- list(type = type, msgs = msgs, link = TRUE)
    data_status(rv_status)
    showNotification(
      tagList(div(do.call(t, c(list(summary$key), summary$args, list(tab = t("tab_data"))))),
              actionLink("go_issues_popup", t("go_to_issues"), icon = icon("table-list"))),
      type = notify, id = "upload_result",
      duration = if (notify == "error") NULL else 8
    )
  })

  observeEvent(input$go_issues, {
    nav_select("tab", "data")
    removeNotification("upload_result")
  })
  observeEvent(input$go_issues_popup, {
    nav_select("tab", "data")
    removeNotification("upload_result")
  })

  observeEvent(input$load_demo, {
    records(make_demo_data())
    set_status(data_status, "info", msg("msg_demo_loaded"))
  })

  observeEvent(input$clear_data, {
    records(empty_records())
    set_status(data_status, "secondary", msg("msg_cleared"))
  })

  date_day_first <- reactive(!identical(input$date_order, "mdy"))

  cleaned <- reactive({
    clean_records(records(), ALIASES, day_first = date_day_first())
  })

  analysis_base <- reactive({
    d <- cleaned()$data
    d <- d[d$valid, , drop = FALSE]
    if (isTRUE(input$dedupe %||% TRUE)) d <- keep_latest_answer(d)
    d
  })

  # Reset the date filter to the full range whenever the data changes.
  observeEvent(records(), {
    d <- isolate(analysis_base())
    if (nrow(d)) {
      updateDateRangeInput(session, "f_applied",
                           start = min(d$date_applied), end = max(d$date_applied))
    }
  })

  filtered <- reactive({
    d <- analysis_base()
    if (length(input$f_subtype)) d <- d[d$permit_subtype %in% input$f_subtype, , drop = FALSE]
    r <- input$f_applied
    if (length(r) == 2 && !anyNA(r)) {
      d <- d[d$date_applied >= r[1] & d$date_applied <= r[2], , drop = FALSE]
    }
    d
  })

  unit <- reactive(input$unit %||% "months")
  unit_div <- reactive(WAIT_UNITS[[unit()]])
  unit_label <- reactive(tr()(paste0("unit_", unit())))

  fmt_wait <- function(days) {
    ifelse(is.na(days), tr()("not_available"),
           paste(fmt_num(days / unit_div(), tr()), unit_label()))
  }

  # ---- Page (re-rendered on language change; input values are preserved) ----
  output$page <- renderUI({
    t <- tr()
    current <- function(id, default = NULL) isolate(input[[id]]) %||% default
    subtype_choices <- c(PERMIT_SUBTYPES$code, "unknown")
    subtype_choices <- stats::setNames(subtype_choices, subtype_label(subtype_choices, t))
    decision_choices <- stats::setNames(DECISIONS, decision_labels(t))
    naive <- span(class = "badge text-bg-light border ms-2 fw-normal", title = t("naive_tooltip"),
                  t("naive_badge"))
    cohort_choices <- stats::setNames(as.character(COHORT_MONTHS), t(paste0("cohort_", COHORT_MONTHS)))
    unit_choices <- stats::setNames(names(WAIT_UNITS), t(paste0("unit_choice_", names(WAIT_UNITS))))
    b <- isolate({
      d <- analysis_base()
      if (nrow(d)) range(d$date_applied) else c(NA, NA)
    })
    applied_range <- current("f_applied", b)
    lang_code <- lang()

    sidebar_ui <- sidebar(
      width = 330, open = "desktop",
      h5(t("sidebar_data")),
      fileInput("upload", t("upload_label"), accept = c(".csv", ".tsv", ".txt", ".xlsx"),
                buttonLabel = t("browse"), placeholder = t("no_file")),
      checkboxInput("append", t("append_label"), value = current("append", FALSE)),
      radioButtons("date_order", t("date_order_label"),
                   choices = stats::setNames(c("dmy", "mdy"), c(t("date_order_dmy"), t("date_order_mdy"))),
                   selected = current("date_order", "dmy")),
      uiOutput("data_status"),
      div(
        class = "d-grid gap-2",
        actionButton("load_demo", t("load_demo"), icon = icon("flask")),
        downloadButton("download_template", t("download_template")),
        downloadButton("download_data", t("download_data")),
        actionButton("clear_data", t("clear_data"), icon = icon("trash"), class = "btn-outline-danger")
      ),
      hr(),
      h5(t("sidebar_filters")),
      selectizeInput("f_subtype", t("filter_subtype"), choices = subtype_choices,
                     selected = current("f_subtype"), multiple = TRUE,
                     options = list(placeholder = t("all"), plugins = list("remove_button"))),
      dateRangeInput("f_applied", t("filter_applied"),
                     start = if (is.na(applied_range[1])) NULL else applied_range[1],
                     end = if (is.na(applied_range[2])) NULL else applied_range[2],
                     language = lang_code, weekstart = 1, separator = t("to")),
      checkboxInput("dedupe", t("dedupe_label"), value = current("dedupe", TRUE)),
      radioButtons("unit", t("unit_label"), choices = unit_choices,
                   selected = current("unit", "months"), inline = TRUE)
    )

    tagList(
      div(
        class = "d-flex flex-wrap align-items-end justify-content-between gap-3 py-3",
        div(h2(class = "mb-1 app-title", t("app_title")),
            p(class = "text-muted mb-0", t("app_subtitle"), " ",
              tags$a(href = SURVEY_ARTICLE_URL, target = "_blank", rel = "noopener",
                     icon("newspaper"), t("survey_article_link")))),
        div(style = "min-width: 11rem;",
            selectInput("lang", t("language"), choices = LANGUAGES, selected = lang_code, width = "100%"))
      ),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar_ui,
        uiOutput("empty_hint"),
        navset_card_underline(
          id = "tab", selected = current("tab", "overview"),
          nav_panel(
            t("tab_overview"), value = "overview",
            uiOutput("value_boxes"),
            layout_columns(
              col_widths = c(6, 6),
              card(card_header(t("plot_status_by_month")),
                   plotOutput("plot_status_month", height = 360)),
              card(card_header(t("plot_km"), naive),
                   plotOutput("plot_km", height = 360),
                   card_footer(class = "small text-muted", t("km_explainer")))
            )
          ),
          nav_panel(
            t("tab_trends"), value = "trends",
            card(fill = FALSE,
                 card_header(class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
                             t("cohort_title"),
                             div(class = "d-flex align-items-center gap-2 small",
                                 t("cohort_period_label"),
                                 div(style = "width: 9rem; margin-bottom: -1rem;",
                                     selectInput("cohort_months", NULL, choices = cohort_choices,
                                                 selected = current("cohort_months", "6"))))),
                 p(class = "small text-muted mb-0", t("cohort_explainer")),
                 DTOutput("cohort_table", fill = FALSE),
                 plotOutput("plot_km_cohort", height = 380)),
            card(card_header(t("plot_wait_vs_applied")),
                 plotOutput("plot_scatter", height = 420),
                 card_footer(class = "small text-muted", t("scatter_explainer"))),
            card(card_header(t("plot_decisions_month"), naive),
                 plotOutput("plot_decision_month", height = 360),
                 card_footer(class = "small text-muted", t("decisions_month_explainer")))
          ),
          nav_panel(
            t("tab_subtypes"), value = "subtypes",
            card(fill = FALSE,
                 card_header(class = "d-flex justify-content-between align-items-center",
                             span(t("subtype_table_title"), naive),
                             downloadButton("download_summary", t("download_summary"), class = "btn-sm")),
                 DTOutput("subtype_table", fill = FALSE),
                 card_footer(class = "small text-muted", t("pooled_note"))),
            card(card_header(t("plot_km_subtype"), naive),
                 plotOutput("plot_km_subtype", height = 420),
                 card_footer(class = "small text-muted", t("km_explainer")))
          ),
          nav_panel(
            tagList(t("tab_data"), uiOutput("issues_badge", inline = TRUE)), value = "data",
            card(fill = FALSE, card_header(t("issues_title")), uiOutput("issues_summary"),
                 DTOutput("issues_table", fill = FALSE)),
            card(fill = FALSE, card_header(t("data_title")), DTOutput("data_table", fill = FALSE))
          ),
          nav_panel(
            t("tab_add"), value = "add",
            card(
              card_header(t("add_title")),
              p(class = "text-muted", t("add_intro")),
              layout_columns(
                col_widths = c(6, 6),
                textInput("new_user_id", t("col_user_id"), value = current("new_user_id", "")),
                selectInput("new_permit_type", t("col_permit_type"),
                            choices = stats::setNames(PERMIT_TYPES, t(paste0("permit_type_", PERMIT_TYPES)))),
                selectInput("new_subtype", t("col_permit_subtype"),
                            choices = subtype_choices[subtype_choices != "unknown"],
                            selected = current("new_subtype", "9")),
                dateInput("new_date_applied", t("col_date_applied"),
                          value = current("new_date_applied", Sys.Date() - 180),
                          max = Sys.Date(), language = lang_code, weekstart = 1),
                radioButtons("new_decision", t("col_decision"), choices = decision_choices,
                             selected = current("new_decision", "waiting")),
                conditionalPanel(
                  "input.new_decision != 'waiting'",
                  dateInput("new_answer_date", t("col_authority_answer_date"),
                            value = current("new_answer_date", Sys.Date()),
                            max = Sys.Date(), language = lang_code, weekstart = 1)
                )
              ),
              div(actionButton("add_record", t("add_button"), icon = icon("plus"), class = "btn-primary")),
              uiOutput("add_status")
            )
          ),
          nav_panel(t("tab_about"), value = "about", uiOutput("about"))
        )
      )
    )
  })

  render_status <- function(rv) {
    renderUI({
      s <- rv()
      if (is.null(s)) return(NULL)
      t <- tr()
      div(class = paste0("alert alert-", s$type, " py-2 px-3 status-msg"),
          lapply(s$msgs, function(m) div(do.call(t, c(list(m$key), m$args, list(tab = t("tab_data")))))),
          if (isTRUE(s$link)) {
            actionLink("go_issues", t("go_to_issues"), icon = icon("table-list"),
                       class = "fw-semibold d-inline-block mt-1")
          })
    })
  }
  output$data_status <- render_status(data_status)
  output$add_status <- render_status(add_status)

  # Count shown on the "Data & issues" tab: red for rows excluded by errors,
  # yellow when there are only warnings.
  output$issues_badge <- renderUI({
    cnt <- issue_counts(cleaned()$issues)
    if (cnt$error_rows > 0) {
      span(class = "badge rounded-pill text-bg-danger ms-1", cnt$error_rows)
    } else if (cnt$warnings > 0) {
      span(class = "badge rounded-pill text-bg-warning ms-1", cnt$warnings)
    }
  })

  output$empty_hint <- renderUI({
    if (nrow(records())) return(NULL)
    div(class = "alert alert-light border", icon("circle-info"), " ", tr()("empty_hint"))
  })

  # ---- Add a record by hand ---------------------------------------------------
  observeEvent(input$add_record, {
    applied <- input$new_date_applied
    if (!length(applied) || is.na(applied)) {
      return(set_status(add_status, "danger", msg("add_error_missing_date")))
    }
    decided <- input$new_decision %in% DECIDED
    answer <- if (decided) input$new_answer_date else NULL
    if (decided && (!length(answer) || is.na(answer))) {
      return(set_status(add_status, "danger", msg("add_error_missing_date")))
    }
    if (decided && answer < applied) {
      return(set_status(add_status, "danger", msg("issue_decision_before_applied")))
    }
    uid <- trimws(input$new_user_id %||% "")
    if (!nzchar(uid)) uid <- paste0("web-", format(Sys.time(), "%Y%m%d%H%M%S"))
    new <- data.frame(
      responder_answer_date = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      authority_answer_date = if (decided) format(answer) else NA_character_,
      user_id = uid,
      permit_type = input$new_permit_type %||% "permanent",
      permit_subtype = input$new_subtype,
      date_applied = format(applied),
      decision = input$new_decision,
      stringsAsFactors = FALSE
    )
    records(rbind(records(), new))
    set_status(add_status, "success", msg("add_success", id = uid))
  })

  # ---- Downloads -------------------------------------------------------------
  output$download_template <- downloadHandler(
    filename = "permit-queue-template.csv",
    content = function(file) write_csv_utf8(template_records(), file)
  )
  output$download_data <- downloadHandler(
    filename = function() paste0("permit-queue-data-", Sys.Date(), ".csv"),
    content = function(file) write_csv_utf8(records(), file)
  )
  output$download_summary <- downloadHandler(
    filename = function() paste0("permit-queue-summary-", Sys.Date(), ".csv"),
    content = function(file) write_csv_utf8(subtype_summary(filtered()), file)
  )

  # ---- Overview ----------------------------------------------------------------
  output$value_boxes <- renderUI({
    t <- tr()
    d <- filtered()
    s <- summary_stats(d)
    km <- if (!s$n) t("not_available") else if (is.na(s$km_median)) t("km_not_reached") else fmt_wait(s$km_median)
    layout_column_wrap(
      width = "210px", fill = FALSE, class = "mb-3",
      value_box(t("vb_applications"), s$n, p(t("vb_applications_sub", decided = s$n_decided)),
                showcase = icon("users")),
      value_box(t("vb_waiting"), s$n_waiting, p(t("vb_waiting_sub")),
                showcase = icon("hourglass-half")),
      value_box(t("vb_km_median"), km, p(t("vb_km_median_sub")),
                showcase = icon("clock"), theme = "primary"),
      value_box(t("vb_median_decided"), fmt_wait(s$median_decided), p(t("vb_median_decided_sub")),
                showcase = icon("calendar-check")),
      value_box(t("vb_approval"), fmt_pct(s$approval_rate, t),
                p(t("vb_approval_sub", yes = s$n_yes, no = s$n_no)), showcase = icon("check")),
      value_box(t("vb_longest_waiting"), fmt_wait(s$longest_waiting), p(t("vb_longest_waiting_sub")),
                showcase = icon("hourglass-end"))
    )
  })

  need_data <- function(d) validate(need(nrow(d) > 0, tr()("no_data")))

  output$plot_status_month <- renderPlot({
    t <- tr()
    d <- filtered()
    need_data(d)
    m <- applications_by_month(d)
    labs_dec <- decision_labels(t)
    m$decision <- factor(labs_dec[m$decision], levels = labs_dec)
    ggplot(m, aes(month, n, fill = decision)) +
      geom_col(width = 25) +
      scale_fill_manual(values = stats::setNames(DECISION_COLORS, labs_dec), name = NULL, drop = FALSE) +
      scale_x_date(date_labels = "%Y-%m") +
      labs(x = t("axis_application_month"), y = t("axis_applications")) +
      theme_app()
  })

  km_plot <- function(curve, colour_by_group) {
    t <- tr()
    p <- ggplot(curve, aes(time / unit_div(), surv))
    p <- if (colour_by_group) {
      p + geom_step(aes(colour = group), linewidth = 1) + labs(colour = NULL)
    } else {
      p + geom_step(colour = PRIMARY, linewidth = 1.1)
    }
    p + geom_hline(yintercept = .5, linetype = "dashed", colour = "grey50") +
      scale_y_continuous(labels = function(x) fmt_pct(x, t), limits = c(0, 1)) +
      labs(x = t("axis_wait", unit = unit_label()), y = t("axis_share_waiting")) +
      theme_app()
  }

  output$plot_km <- renderPlot({
    d <- filtered()
    need_data(d)
    km_plot(km_curve(d), FALSE)
  })

  # ---- Trends ------------------------------------------------------------------
  output$plot_scatter <- renderPlot({
    t <- tr()
    d <- filtered()
    need_data(d)
    labs_dec <- decision_labels(t)
    d$status <- factor(labs_dec[d$decision], levels = labs_dec)
    ggplot(d, aes(date_applied, wait_days / unit_div(), colour = status, shape = status)) +
      geom_point(size = 2.4, alpha = .8, stroke = 1) +
      scale_colour_manual(values = stats::setNames(DECISION_COLORS, labs_dec), name = NULL, drop = FALSE) +
      scale_shape_manual(values = stats::setNames(DECISION_SHAPES, labs_dec), name = NULL, drop = FALSE) +
      scale_x_date(date_labels = "%Y-%m") +
      labs(x = t("axis_date_applied"), y = t("axis_wait", unit = unit_label())) +
      theme_app()
  })

  output$plot_decision_month <- renderPlot({
    t <- tr()
    m <- decisions_by_month(filtered())
    validate(need(nrow(m) > 0, t("no_decisions")))
    k <- unit_div()
    ggplot(m, aes(month, median / k)) +
      geom_ribbon(aes(ymin = p25 / k, ymax = p75 / k), fill = PRIMARY, alpha = .12) +
      (if (nrow(m) > 1) geom_line(colour = PRIMARY, linewidth = 1)) +
      geom_point(aes(size = n), colour = PRIMARY) +
      scale_size_area(max_size = 6, name = t("legend_n")) +
      scale_x_date(date_labels = "%Y-%m") +
      expand_limits(y = 0) +
      labs(x = t("axis_decision_month"), y = t("axis_median_wait", unit = unit_label())) +
      theme_app()
  })

  # ---- Application cohorts ----------------------------------------------------
  cohort_months <- reactive(as.integer(input$cohort_months %||% "6"))

  output$cohort_table <- renderDT({
    t <- tr()
    s <- cohort_summary(filtered(), cohort_months())
    k <- unit_div()
    km <- ifelse(is.na(s$km_median), t("km_not_reached"), fmt_num(s$km_median / k, t))
    show <- data.frame(
      s$cohort, s$n, s$n_decided, s$n_waiting, km,
      fmt_pct(s$decided_6m, t), fmt_pct(s$decided_12m, t), fmt_num(s$max_followup / k, t),
      stringsAsFactors = FALSE
    )
    names(show) <- c(t("col_cohort"), t("col_n"), t("col_n_decided"), t("col_n_waiting"),
                     paste0(t("col_km_median"), " (", unit_label(), ")"),
                     t("col_decided_6m"), t("col_decided_12m"),
                     paste0(t("col_max_followup"), " (", unit_label(), ")"))
    datatable(show, rownames = FALSE, options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                                     language = dt_language(t)))
  })

  output$plot_km_cohort <- renderPlot({
    d <- filtered()
    need_data(d)
    d$cohort <- application_cohort(d$date_applied, cohort_months())
    curve <- km_curve(d, "cohort")
    n <- table(d$cohort)
    curve$group <- paste0(curve$group, " (n=", n[curve$group], ")")
    groups <- sort(unique(curve$group))
    km_plot(curve, TRUE) +
      scale_colour_manual(values = stats::setNames(cohort_palette(length(groups)), groups)) +
      guides(colour = guide_legend(ncol = 3))
  })

  # ---- Sub-types ---------------------------------------------------------------
  output$subtype_table <- renderDT({
    t <- tr()
    s <- subtype_summary(filtered())
    k <- unit_div()
    wait_cols <- c("p25", "median_decided", "p75", "km_median", "longest_waiting")
    show <- data.frame(
      subtype_label(s$permit_subtype, t), s$n, s$n_decided, s$n_waiting,
      fmt_pct(s$approval_rate, t),
      lapply(s[wait_cols], function(x) fmt_num(x / k, t)),
      stringsAsFactors = FALSE
    )
    names(show) <- c(t("col_permit_subtype"), t("col_n"), t("col_n_decided"), t("col_n_waiting"),
                     t("col_approval_rate"), paste0(t(paste0("col_", wait_cols)), " (", unit_label(), ")"))
    datatable(show, rownames = FALSE, options = list(dom = "t", paging = FALSE, language = dt_language(t)))
  })

  output$plot_km_subtype <- renderPlot({
    t <- tr()
    d <- filtered()
    need_data(d)
    curve <- km_curve(d, "permit_subtype")
    curve$group <- subtype_label(curve$group, t)
    km_plot(curve, TRUE) + guides(colour = guide_legend(ncol = 2))
  })

  # ---- Data & issues -------------------------------------------------------
  output$issues_summary <- renderUI({
    t <- tr()
    cl <- cleaned()
    iss <- cl$issues
    n_valid <- sum(cl$data$valid)
    p(class = "small",
      t("issues_summary",
        total = nrow(cl$data), valid = n_valid,
        errors = length(unique(iss$row[iss$severity == "error"])),
        warnings = sum(iss$severity == "warning"),
        superseded = n_valid - nrow(analysis_base())))
  })

  output$issues_table <- renderDT({
    t <- tr()
    iss <- cleaned()$issues
    show <- data.frame(
      iss$row, t(paste0("col_", iss$column, recycle0 = TRUE)), iss$value, t(iss$problem),
      t(paste0("severity_", iss$severity, recycle0 = TRUE)), stringsAsFactors = FALSE
    )
    names(show) <- t(c("col_row", "col_column", "col_value", "col_problem", "col_severity"))
    datatable(show, rownames = FALSE, options = list(pageLength = 10, language = dt_language(t)))
  })

  output$data_table <- renderDT({
    t <- tr()
    d <- filtered()
    show <- data.frame(
      d$row,
      ifelse(is.na(d$responder_answer_date), "", format(d$responder_answer_date, "%Y-%m-%d %H:%M")),
      ifelse(is.na(d$authority_answer_date), "", format(d$authority_answer_date)),
      d$user_id,
      t(paste0("permit_type_", d$permit_type, recycle0 = TRUE)),
      subtype_label(d$permit_subtype, t),
      format(d$date_applied),
      unname(decision_labels(t)[d$decision]),
      fmt_num(d$wait_days / unit_div(), t),
      stringsAsFactors = FALSE
    )
    names(show) <- c(t(c("col_row", "col_responder_answer_date", "col_authority_answer_date",
                         "col_user_id", "col_permit_type",
                         "col_permit_subtype", "col_date_applied", "col_decision")),
                     paste0(t("col_wait"), " (", unit_label(), ")"))
    datatable(show, rownames = FALSE, options = list(pageLength = 15, language = dt_language(t)))
  })

  # ---- About / schema ---------------------------------------------------------
  output$about <- renderUI({
    t <- tr()
    schema_rows <- lapply(SCHEMA_COLUMNS, function(col) {
      tags$tr(tags$td(tags$code(col)), tags$td(t(paste0("col_", col))),
              tags$td(t(paste0("fmt_", col))), tags$td(t(paste0("desc_", col))))
    })
    subtype_rows <- lapply(PERMIT_SUBTYPES$code, function(code) {
      key <- paste0("subtype_", code)
      tags$tr(tags$td(tags$code(code)),
              tags$td(translate(TRANSLATIONS, "en", key)),
              tags$td(translate(TRANSLATIONS, "da", key)),
              tags$td(translate(TRANSLATIONS, "tr", key)))
    })
    tagList(
      h4(t("about_title")),
      p(class = "small text-muted", icon("code-branch"), " ",
        t("about_version", version = APP_VERSION), " \u00b7 ",
        tags$a(href = CHANGELOG_URL, target = "_blank", rel = "noopener", t("about_changelog"))),
      p(t("about_purpose")),
      p(icon("newspaper"), " ", t("about_survey"), " ",
        tags$a(href = SURVEY_ARTICLE_URL, target = "_blank", rel = "noopener", t("survey_article_link"))),
      div(class = "alert alert-secondary", icon("lock"), " ", t("about_privacy")),
      h5(class = "mt-4", t("about_schema_title")),
      p(t("about_schema_intro")),
      tags$table(class = "table table-sm",
                 tags$thead(tags$tr(tags$th(t("schema_column")), tags$th(t("schema_label")),
                                    tags$th(t("schema_format")), tags$th(t("schema_description")))),
                 tags$tbody(schema_rows)),
      h5(class = "mt-4", t("about_subtypes_title")),
      p(t("about_subtypes_intro"), " ", tags$a(href = VAN66P_URL, target = "_blank", "VAN66P")),
      tags$table(class = "table table-sm",
                 tags$thead(tags$tr(tags$th(t("schema_code")), tags$th("English"),
                                    tags$th("Dansk"), tags$th("T\u00fcrk\u00e7e"))),
                 tags$tbody(subtype_rows)),
      h5(class = "mt-4", t("about_method_title")),
      tags$ul(
        tags$li(t("about_method_wait")),
        tags$li(t("about_method_km")),
        tags$li(t("about_method_cohorts")),
        tags$li(t("about_method_dedupe")),
        tags$li(t("about_method_bias"))
      )
    )
  })
}

shinyApp(ui, server)
