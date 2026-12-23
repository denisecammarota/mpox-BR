# Dashboard: mpox in Brazil. Run 01_read_data.R and 02_nowcasting.R first
library(shiny)
library(bs4Dash)
library(tidyverse)
library(plotly)
library(shinymanager)

# Login #################################################################
# User and password come from environment variables, never from this file
app_user <- Sys.getenv("MPOX_USER")
app_pass <- Sys.getenv("MPOX_PASSWORD")
if (app_user == "" || app_pass == "")
  stop("Define MPOX_USER and MPOX_PASSWORD (see .Renviron).")
credentials <- data.frame(user = app_user, password = app_pass,
                          stringsAsFactors = FALSE)

meta <- readRDS("output/mpox_series.rds")
nc   <- readRDS("output/mpox_nowcast.rds")
if (nc$last_week != meta$last_week)
  stop("Nowcasting is out of date: run 02_nowcasting.R again.")
if (!"engine" %in% names(nc$nowcast))
  stop("output/mpox_nowcast.rds is from an older script: run 02_nowcasting.R again.")

# Models available, with their labels and colors (line, 50% CI, 95% CI)
eng_lab <- c(inla = "INLA", mgcv = "mgcv")
eng_col <- list(
  inla = c("#d66b00", "rgba(214,107,0,0.35)", "rgba(214,107,0,0.18)"),
  mgcv = c("#00857a", "rgba(0,133,122,0.35)", "rgba(0,133,122,0.18)"))
choices <- setNames(nc$engines, eng_lab[nc$engines])
if (length(choices) > 1) choices <- c(choices, "Os dois" = "both")

year_now <- 2026
series   <- meta$series
ufs      <- c("Brasil", sort(setdiff(unique(series$uf), "Brasil")))
fmt      <- function(x) format(round(x), big.mark = ".", decimal.mark = ",", trim = TRUE)
week_lab <- function(d) sprintf("SE %02d/%d", epiweek(d), epiyear(d))

ui <- bs4DashPage(
  title = "Mpox Brasil", dark = NULL, help = NULL,
  header = bs4DashNavbar(title = bs4DashBrand("Mpox Brasil")),
  sidebar = bs4DashSidebar(
    skin = "light",
    bs4SidebarMenu(
      bs4SidebarMenuItem(paste("Nowcasting", year_now), tabName = "nowcasting",
                         icon = icon("chart-line")),
      bs4SidebarMenuItem("Série histórica", tabName = "serie",
                         icon = icon("clock-rotate-left"))),
    selectInput("uf", "Local", choices = ufs, selected = "Brasil")),
  body = bs4DashBody(bs4TabItems(
    bs4TabItem("nowcasting",
               fluidRow(
                 bs4ValueBoxOutput("vb_year", width = 4),
                 bs4ValueBoxOutput("vb_obs", width = 4),
                 bs4ValueBoxOutput("vb_now", width = 4)),
               bs4Card(width = 12, title = textOutput("title_now", inline = TRUE),
                       collapsible = FALSE,
                       radioButtons("engine", "Modelo", choices = choices, inline = TRUE),
                       uiOutput("msg"), plotlyOutput("p_now", height = 430),
                       footer = textOutput("note"))),
    bs4TabItem("serie",
               bs4Card(width = 12, title = textOutput("title_series", inline = TRUE),
                       collapsible = FALSE, plotlyOutput("p_series", height = 430)))
  ))
)

server <- function(input, output, session) {
  auth <- secure_server(check_credentials = check_credentials(credentials),
                        timeout = 60)   # minutes without activity
  
  # No data leaves the server before login
  s_uf   <- reactive({
    req(auth$user, input$uf)
    series %>% filter(uf == input$uf)
  })
  sel    <- reactive({
    req(input$engine)
    if (input$engine == "both") nc$engines else input$engine
  })
  s_year <- reactive(s_uf() %>% filter(ano == year_now))
  n_uf   <- reactive({
    req(auth$user, input$uf)
    nc$nowcast %>% filter(uf == input$uf, engine %in% sel(),
                          epiyear(week_start) == year_now)
  })
  
  output$title_now    <- renderText(paste0("Casos por semana de início dos sintomas, ",
                                           input$uf, ", ", year_now))
  output$title_series <- renderText(paste0("Casos por semana de início dos sintomas, ",
                                           input$uf))
  
  output$vb_year <- renderbs4ValueBox(bs4ValueBox(
    h3(fmt(sum(s_year()$casos))), paste("Notificados com início em", year_now),
    icon = icon("virus"), color = "primary"))
  output$vb_obs <- renderbs4ValueBox(bs4ValueBox(
    h3(fmt(tail(s_uf()$casos, 1))),
    paste("Notificados na", week_lab(meta$last_week)),
    icon = icon("file-medical"), color = "secondary"))
  output$vb_now <- renderbs4ValueBox({
    l <- n_uf() %>% filter(week_start == meta$last_week)
    txt <- paste0(fmt(l$Median), " (", fmt(l$LI), " a ", fmt(l$LS), ")")
    value <- if (nrow(l) == 0) h3("–") else if (nrow(l) == 1) h3(txt) else
      # Same height as one h3, so the three boxes stay aligned
      div(style = "font-size:1.15rem; font-weight:700; line-height:1.3; margin-bottom:.45rem",
          lapply(seq_len(nrow(l)), function(i) div(paste0(eng_lab[l$engine[i]], ": ", txt[i]))))
    bs4ValueBox(
      value, paste0("Estimados na ", week_lab(meta$last_week), " (IC 95%)"),
      icon = icon("chart-line"), color = "warning")
  })
  
  output$msg <- renderUI({
    none <- setdiff(sel(), n_uf()$engine)
    if (length(none) > 0) p(class = "text-muted",
                            paste0("Sem nowcasting para ", input$uf, " (", paste(eng_lab[none], collapse = " e "),
                                   "): menos de ", nc$min_cases, " casos na janela do modelo, ou estimativa instável."))
  })
  
  output$p_now <- renderPlotly({
    s <- s_year(); n <- n_uf()
    validate(need(nrow(s) > 0, paste("Sem dados em", year_now)))
    p <- plot_ly()
    for (e in unique(n$engine)) {
      d <- n %>% filter(engine == e); k <- eng_col[[e]]; lab <- eng_lab[[e]]
      p <- p %>%
        add_ribbons(data = d, x = ~week_start, ymin = ~LI, ymax = ~LS,
                    name = paste(lab, "IC 95%"), line = list(width = 0),
                    fillcolor = k[3], hoverinfo = "skip")
      # With both models, only the 95% interval, so the chart stays readable
      if (length(sel()) == 1) p <- p %>%
        add_ribbons(data = d, x = ~week_start, ymin = ~LIb, ymax = ~LSb,
                    name = paste(lab, "IC 50%"), line = list(width = 0),
                    fillcolor = k[2], hoverinfo = "skip")
      p <- p %>%
        add_trace(data = d, x = ~week_start, y = ~Median, type = "scatter",
                  mode = "lines+markers", name = paste(lab, "mediana"),
                  line = list(color = k[1], width = 2), marker = list(color = k[1]),
                  hoverinfo = "text",
                  text = paste0(week_lab(d$week_start), "<br>", lab, ": ", fmt(d$Median),
                                " (", fmt(d$LI), " a ", fmt(d$LS), ")"))
    }
    ticks <- s$week_start[s$semana %% 4 == 1]
    p %>%
      add_trace(data = s, x = ~week_start, y = ~casos, type = "scatter", mode = "lines",
                name = "Notificados", line = list(color = "#1f3a5f", width = 2),
                hoverinfo = "text",
                text = ~paste0(week_lab(week_start), "<br>Notificados: ", fmt(casos))) %>%
      layout(xaxis = list(title = paste("Semana epidemiológica,", year_now),
                          tickvals = ticks, ticktext = epiweek(ticks)),
             yaxis = list(title = "Casos", rangemode = "tozero"),
             legend = list(orientation = "h", y = 1.12), hovermode = "x") %>%
      config(displaylogo = FALSE)
  })
  
  output$note <- renderText(paste0(
    "Casos confirmados e prováveis. Dados até ", format(meta$last_report, "%d/%m/%Y"),
    "; última semana completa: ", week_lab(meta$last_week),
    ". Modelo: nowcaster (", paste(eng_lab[sel()], collapse = " e "), "), atraso máximo de ", nc$Dmax,
    " semanas, janela de ", nc$wdw, " semanas."))
  
  output$p_series <- renderPlotly(
    plot_ly(s_uf(), x = ~week_start, y = ~casos, type = "scatter", mode = "lines",
            line = list(color = "#1f3a5f", width = 2), hoverinfo = "text",
            text = ~paste0(week_lab(week_start), "<br>Notificados: ", fmt(casos))) %>%
      layout(xaxis = list(title = "Início dos sintomas"),
             yaxis = list(title = "Casos", rangemode = "tozero")) %>%
      config(displaylogo = FALSE))
}

shinyApp(secure_app(ui, language = "pt-BR"), server)