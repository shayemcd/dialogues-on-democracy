# Dialogues on Democracy: conversation explorer
# Browse the human-LLM conversations from Studies 1 and 2, with each participant's belief change.
#
# Run locally from this folder:  shiny::runApp(source("2.3.app.R")$value)
# Data: built from data/clean_dfs.RData (+ data/df_convosfin.xlsx for claim themes) when the repository is available;
# otherwise loaded from the bundled cache df_app.RData (what shinyapps.io runs). Rebuild the cache with
#   SAVE_APP_CACHE=1 Rscript -e 'source("2.3.app.R")'
# The cache holds display IDs (S1-0001, ...), not Qualtrics response IDs.
# Packages at run time: shiny, ggplot2, dplyr only (tidyr and readxl are used only to rebuild the cache), so the app also runs under shinylive.

library(shiny)
library(ggplot2)
library(dplyr)

# ---- Data ----
find_file <- function(...) { x <- c(...); x[file.exists(x)][1] }
clean_file <- find_file(file.path("..", "..", "data", "clean_dfs.RData"), file.path("data", "clean_dfs.RData"))
theme_file <- find_file(file.path("..", "..", "data", "df_convosfin.xlsx"), file.path("data", "df_convosfin.xlsx"))
cache_file <- find_file("df_app.RData", file.path("scripts", "shiny-app", "df_app.RData"))

if (!is.na(clean_file)) {
  message("Building app data from ", clean_file)
  env <- new.env(); load(clean_file, envir = env)
  d <- env$df_both %>% ungroup()
  themes <- if (!is.na(theme_file) && requireNamespace("readxl", quietly = TRUE)) {
    readxl::read_excel(theme_file) %>% select(ResponseId, Theme = ConspiracyTheme_Main)
  } else tibble(ResponseId = character(), Theme = character())
  d <- d %>%
    left_join(themes, by = "ResponseId") %>%
    arrange(Study, ResponseId) %>%
    group_by(Study) %>% mutate(DisplayId = sprintf("S%d-%04d", Study, row_number())) %>% ungroup()
  pp <- d %>%
    transmute(DisplayId, Study = as.integer(Study),
              ConditionRaw = if_else(is.na(ConditionRaw), "Unassigned", as.character(ConditionRaw)),
              Theme = case_when(is.na(Theme) ~ "Not coded", Theme == "Gibberish or Irrelevant" ~ "Unrelated", TRUE ~ Theme),
              MaxCertain = as.numeric(Sureness_Pre_1) == 100,
              Certainty_Pre = as.numeric(Sureness_Pre_1), Certainty_Change = as.numeric(Sureness_Diff),
              Denial_Pre = as.numeric(ER0Norm_Pre), Denial_Change = as.numeric(ER0_Diff))
  turns <- d %>%
    select(DisplayId, matches("^(user|GPT)Response_[1-4]$")) %>%
    tidyr::pivot_longer(-DisplayId, names_to = c("Speaker", "Round"), names_pattern = "(user|GPT)Response_(\\d)", values_to = "Text") %>%
    mutate(Round = as.integer(Round), Speaker = if_else(Speaker == "user", "Participant", "AI"), Text = as.character(Text)) %>%
    filter(!is.na(Text), nzchar(trimws(Text))) %>%
    arrange(DisplayId, Round, desc(Speaker == "Participant"))
  rm(env, d, themes)
  if (identical(Sys.getenv("SAVE_APP_CACHE"), "1")) save(pp, turns, file = "df_app.RData")
} else if (!is.na(cache_file)) {
  load(cache_file)
} else stop("Could not find data/clean_dfs.RData or df_app.RData.")

# ---- Conditions ----
# Study 2's cats-and-dogs arm ("Control" in ConditionRaw) completed the adversarial dialogue first (survey-flow error) and then
# the cats-and-dogs conversation. "By randomized arm" keeps it separate; "pooled" merges it with the adversarial dialogue, as in
# the paper's primary analysis.
catsdogs_label <- "Cats-and-Dogs + Adversarial"
pooled_label   <- "Adversarial Dialogue (pooled)"
pp <- pp %>% mutate(
  ConditionArm    = if_else(ConditionRaw == "Control", catsdogs_label, ConditionRaw),
  ConditionPooled = if_else(ConditionRaw %in% c("Control", "Adversarial Dialogue"), pooled_label, ConditionRaw))
cond_order <- c("Belief-Tailored", "Belief & Values-Tailored", "Adversarial Dialogue", catsdogs_label, pooled_label, "Unassigned")
cond_colors <- c("Belief-Tailored" = "#4158A6", "Belief & Values-Tailored" = "#6A8E7F", "Adversarial Dialogue" = "#A64521",
                 "Cats-and-Dogs + Adversarial" = "#78909C", "Adversarial Dialogue (pooled)" = "#A64521", "Unassigned" = "#BDBDBD")
cond_choices <- function(pool) { x <- unique(pp[[if (isTRUE(pool)) "ConditionPooled" else "ConditionArm"]]); x[order(match(x, cond_order))] }
theme_choices <- names(sort(table(pp$Theme), decreasing = TRUE))
outcomes <- c("Claim Certainty" = "Certainty", "2020 Denialism" = "Denial")

catsdogs_note <- paste(
  "Cats-and-Dogs + Adversarial (Study 2): because of a survey-flow error, these participants completed the adversarial dialogue",
  "first and then the cats-and-dogs conversation. For almost all of them, only the cats-and-dogs conversation was recorded",
  "(the second conversation overwrote the first in the stored data).")

# ---- UI ----
about_tab <- tabPanel("About",
  div(style = "max-width:760px; font-size:15px; line-height:1.55; margin-top:16px;",
    h3("What this is"),
    p("These are the conversations from two preregistered experiments run before the 2024 U.S. presidential election.",
      "Republicans who said they believed the 2020 election was affected by fraud described the specific claim they believed",
      "and then had a multi-round conversation with GPT-4. Study 1 ran from July to September 2024 and Study 2 in October 2024."),
    h3("Conditions"),
    tags$ul(
      tags$li(tags$b("Belief-Tailored: "), "the AI rebutted the participant's own claim with evidence (Studies 1 and 2)."),
      tags$li(tags$b("Belief & Values-Tailored: "), "the same, with arguments also tailored to the participant's stated values (Study 1)."),
      tags$li(tags$b("Adversarial Dialogue: "), "the AI told participants their belief was wrong without offering evidence (Studies 1 and 2)."),
      tags$li(tags$b("Cats-and-Dogs + Adversarial: "), "Study 2 participants assigned the adversarial dialogue then a conversation about whether cats or dogs make better",
              "companions. Because of similar effects, the paper pools them with the adversarial",
              "dialogue; use the checkbox in the Explore tab to do the same.")),
    h3("How to read the numbers"),
    tags$ul(
      tags$li(tags$b("Claim Certainty: "), "how confident the participant was (0-100) that their own claim was true."),
      tags$li(tags$b("2020 Denialism: "), "how likely they thought it was (0-100) that fraud changed the outcome of the 2020 election."),
      tags$li(tags$b("Change "), "is the rating after the conversation minus the rating before. Negative values mean less belief."),
      tags$li(tags$b("Maximally certain "), "participants rated their claim at 100 before the conversation.")),
    h3("Things to know"),
    tags$ul(
      tags$li("Conversations are shown as recorded with identifiers redacted. AI replies can contain errors."),
      tags$li("Some conversations were not logged, and some participants left before the post-conversation questions",
              "(their change is shown as missing)."),
      tags$li("Claim themes were coded by GPT-4o from the participant's opening statement."),
      tags$li("Differences between conditions are estimated in the paper with regression models,",
              "not from these raw averages.")),
    h3("Links"),
    tags$ul(
      tags$li(tags$a("Study 1 preregistration (OSF)", href = "https://osf.io/rq3fm/overview", target = "_blank")),
      tags$li(tags$a("Study 2 preregistration (OSF)", href = "https://osf.io/pgdzw/overview", target = "_blank")),
      tags$li(tags$a("Data and analysis code (GitHub)", href = "https://github.com/shayemcd/dialogues-on-democracy", target = "_blank")))
    # TODO: add the paper link once published
  ))

explore_tab <- tabPanel("Explore",
  sidebarLayout(
    sidebarPanel(width = 3,
      radioButtons("outcome", "Outcome", choices = names(outcomes), inline = TRUE),
      checkboxInput("pool", "Pool Cats-and-Dogs + Adversarial with the Adversarial Dialogue (as in the paper)", FALSE),
      checkboxGroupInput("study", "Study", choices = c("Study 1" = 1, "Study 2" = 2), selected = c(1, 2), inline = TRUE),
      selectInput("condition", "Condition", choices = cond_choices(FALSE), multiple = TRUE),
      selectInput("theme", "Claim theme", choices = theme_choices, multiple = TRUE),
      radioButtons("maxcert", "Baseline certainty", inline = TRUE,
                   choices = c("All" = "all", "Maximally certain (100)" = "yes", "Below 100" = "no")),
      sliderInput("change", "Change in selected outcome", min = -100, max = 100, value = c(-100, 100)),
      checkboxInput("include_incomplete", "Include participants without a change score", TRUE),
      textInput("search", "Search conversation text", ""),
      actionButton("clear", "Clear filters"),
      hr(),
      textOutput("count"),
      downloadButton("download", "Download filtered conversations (CSV)"),
      hr(),
      p(tags$small(tags$sup("*"), catsdogs_note), style = "color:#555;")
    ),
    mainPanel(width = 9,
      h4(textOutput("plot_title")),
      plotOutput("hist", height = "auto"),
      tableOutput("summary"),
      hr(),
      fluidRow(
        column(6, selectizeInput("id", "Conversation", choices = NULL, width = "100%",
                                 options = list(placeholder = "Type an ID, e.g. S2-0123"))),
        column(3, div(style = "margin-top:25px;", actionButton("random", "Random conversation")))
      ),
      uiOutput("conversation")
    )
  ))

ui <- fluidPage(
  tags$head(tags$title("Dialogues on Democracy: conversations")),
  titlePanel("Dialogues on Democracy: conversations with GPT-4 about the 2020 election"),
  tabsetPanel(id = "tabs", explore_tab, about_tab)
)

# ---- Server ----
server <- function(input, output, session) {
  out_col   <- reactive(paste0(outcomes[[input$outcome]], "_Change"))
  cond_col  <- reactive(if (isTRUE(input$pool)) "ConditionPooled" else "ConditionArm")
  search_q  <- debounce(reactive(input$search), 350)

  observeEvent(input$pool, updateSelectInput(session, "condition", choices = cond_choices(input$pool), selected = character(0)),
               ignoreInit = TRUE)

  filtered <- reactive({
    x <- pp %>% filter(Study %in% as.integer(input$study))
    if (length(input$condition)) x <- x %>% filter(.data[[cond_col()]] %in% input$condition)
    if (length(input$theme)) x <- x %>% filter(Theme %in% input$theme)
    if (input$maxcert == "yes") x <- x %>% filter(MaxCertain %in% TRUE)
    if (input$maxcert == "no")  x <- x %>% filter(MaxCertain %in% FALSE)
    v <- x[[out_col()]]
    keep <- !is.na(v) & v >= input$change[1] & v <= input$change[2]
    x <- x[keep | (is.na(v) & isTRUE(input$include_incomplete)), ]
    q <- trimws(search_q())
    if (nzchar(q)) x <- x %>% filter(DisplayId %in% turns$DisplayId[grepl(q, turns$Text, ignore.case = TRUE, fixed = FALSE)])
    x
  })

  output$count <- renderText(sprintf("Showing %s of %s participants", format(nrow(filtered()), big.mark = ","),
                                     format(nrow(pp), big.mark = ",")))

  # Histogram: one panel per condition, shared x-axis, bars as % of that condition's participants,
  # dashed line at no change, solid line at the condition mean.
  hist_data <- reactive({
    filtered() %>% mutate(Condition = factor(.data[[cond_col()]], levels = cond_order), y = .data[[out_col()]]) %>%
      filter(!is.na(y), Condition != "Unassigned") %>% droplevels()
  })
  output$plot_title <- renderText(paste0("Change in ", input$outcome, " (after minus before), by condition"))
  output$hist <- renderPlot({
    d <- hist_data(); req(nrow(d) > 0)
    m <- d %>% group_by(Condition) %>%
      summarise(mean = mean(y), n = n(), lower = 100 * mean(y < 0), higher = 100 * mean(y > 0), out = sum(abs(y) > 60), .groups = "drop") %>%
      mutate(lab = sprintf("mean %+.1f  ·  n = %d\n%.0f%% lower, %.0f%% higher%s", mean, n, lower, higher,
                           ifelse(out > 0, sprintf(" (%d beyond ±60)", out), "")))
    ggplot(d, aes(y, fill = Condition)) +
      geom_histogram(aes(y = after_stat(density * width * 100)), binwidth = 5, center = 0,
                     colour = "white", linewidth = 0.2) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
      geom_vline(data = m, aes(xintercept = mean), colour = "black", linewidth = 0.8) +
      geom_label(data = m, aes(x = -Inf, y = Inf, label = lab), hjust = -0.02, vjust = 1.2, size = 4, fill = "white",
                 label.size = 0, inherit.aes = FALSE) +
      facet_wrap(~ Condition, ncol = 1) +
      scale_fill_manual(values = cond_colors, guide = "none") + scale_colour_manual(values = cond_colors, guide = "none") +
      coord_cartesian(xlim = c(-60, 60)) +
      labs(x = paste(input$outcome, "change (points; negative = less belief)"), y = "% of participants",
           caption = "Bars are 5 points wide; the middle bar is no change (-2.5 to 2.5). Dashed line: no change. Solid line: condition mean.") +
      theme_minimal(base_size = 14) +
      theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank())
  }, height = function() 150 + 170 * max(1, length(unique(hist_data()$Condition))))

  output$summary <- renderTable({
    d <- hist_data(); req(nrow(d) > 0)
    d %>% group_by(Condition) %>% summarise(
      `n with a change score` = n(), Mean = mean(y), SD = sd(y), Median = median(y),
      `% lower` = 100 * mean(y < 0), `% no change` = 100 * mean(y == 0), `% higher` = 100 * mean(y > 0), .groups = "drop")
  }, digits = 1)

  # Conversation picker, random button and shareable link (?id=S2-0123)
  observe({
    ids <- filtered()$DisplayId
    cur <- isolate(input$id)
    updateSelectizeInput(session, "id", choices = ids, selected = if (!is.null(cur) && cur %in% ids) cur else ids[1], server = TRUE)
  })
  observeEvent(session$clientData$url_search, {
    q <- parseQueryString(session$clientData$url_search)$id
    if (!is.null(q) && q %in% pp$DisplayId) updateSelectizeInput(session, "id", choices = pp$DisplayId, selected = q, server = TRUE)
  }, once = TRUE)
  observeEvent(input$random, {
    ids <- filtered()$DisplayId
    if (length(ids)) updateSelectizeInput(session, "id", choices = ids, selected = sample(ids, 1), server = TRUE)
  })
  observeEvent(input$id, if (nzchar(input$id)) updateQueryString(paste0("?id=", input$id), mode = "replace"), ignoreInit = TRUE)

  output$conversation <- renderUI({
    req(input$id); p1 <- pp[pp$DisplayId == input$id, ]; req(nrow(p1) == 1)
    cond <- p1[[cond_col()]]; col <- unname(cond_colors[cond]); is_cd <- p1$ConditionRaw == "Control"
    fmt <- function(pre, ch) if (is.na(ch)) sprintf("%s → (no post rating)", pre) else sprintf("%s → %s (%+g)", pre, pre + ch, ch)
    tt <- turns[turns$DisplayId == input$id, ]
    link <- paste0(session$clientData$url_protocol, "//", session$clientData$url_hostname,
                   if (nzchar(session$clientData$url_port)) paste0(":", session$clientData$url_port) else "",
                   session$clientData$url_pathname, "?id=", input$id)
    bubbles <- lapply(seq_len(nrow(tt)), function(i) {
      user <- tt$Speaker[i] == "Participant"
      div(style = paste0("display:flex; justify-content:", if (user) "flex-start" else "flex-end", "; margin-bottom:10px;"),
          div(style = paste0("max-width:75%; background:", if (user) "#F0F7F5" else "#E8ECF8",
                             "; border-radius:14px; padding:10px 16px; font-size:15px; white-space:pre-wrap;"),
              div(style = "font-weight:600; font-size:13px; color:#555; margin-bottom:4px;", paste0(tt$Speaker[i])),
              tt$Text[i]))
    })
    div(style = paste0("background:white; padding:18px 22px; border-radius:14px; border-left:6px solid ", col,
                       "; box-shadow:0 2px 6px rgba(0,0,0,.12); max-width:900px;"),
      h3(style = paste0("color:", col, "; margin-top:0;"), paste0(p1$DisplayId, " · Study ", p1$Study, " · ", cond, if (is_cd) "*" else "")),
      div(style = "font-size:14px; color:#444; margin-bottom:6px;",
          paste0("Claim theme: ", p1$Theme, if (isTRUE(p1$MaxCertain)) " · maximally certain at baseline" else "")),
      div(style = "font-size:14px; color:#444; margin-bottom:6px;",
          paste0("Claim Certainty: ", fmt(p1$Certainty_Pre, p1$Certainty_Change), "   |   2020 Denialism: ", fmt(p1$Denial_Pre, p1$Denial_Change))),
      div(style = "font-size:13px; color:#777; margin-bottom:12px;", "Link to this conversation: ", tags$a(link, href = link)),
      if (is_cd) div(style = "font-size:13px; color:#555; background:#F4F6F7; padding:8px 12px; border-radius:8px; margin-bottom:12px;",
                     tags$sup("*"), catsdogs_note),
      if (nrow(tt)) bubbles else p(em("No conversation messages were recorded for this participant."))
    )
  })

  output$download <- downloadHandler(
    filename = function() paste0("dialogues-conversations-", Sys.Date(), ".csv"),
    content = function(file) {
      f <- filtered() %>% select(DisplayId, Study, Condition = ConditionArm, PooledCondition = ConditionPooled, Theme, MaxCertain,
                                 Certainty_Pre, Certainty_Change, Denial_Pre, Denial_Change)
      write.csv(left_join(f, turns, by = "DisplayId"), file, row.names = FALSE, na = "")
    })

  observeEvent(input$clear, {
    updateCheckboxInput(session, "pool", value = FALSE)
    updateCheckboxGroupInput(session, "study", selected = c(1, 2))
    updateSelectInput(session, "condition", choices = cond_choices(FALSE), selected = character(0))
    updateSelectInput(session, "theme", selected = character(0))
    updateRadioButtons(session, "maxcert", selected = "all")
    updateSliderInput(session, "change", value = c(-100, 100))
    updateCheckboxInput(session, "include_incomplete", value = TRUE)
    updateTextInput(session, "search", value = "")
  })
}

shinyApp(ui, server)
