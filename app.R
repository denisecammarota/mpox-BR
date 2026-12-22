# Dashboard: mpox in Brazil. Run 01_read_data.R and 02_nowcasting.R first
library(shiny)
library(bs4Dash)
library(tidyverse)
library(plotly)

meta <- readRDS("output/mpox_series.rds")
nc   <- readRDS("output/mpox_nowcast.rds")
if (nc$last_week != meta$last_week)
  stop("Nowcasting is out of date: run 02_nowcasting.R again.")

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
                       uiOutput("msg"), plotlyOutput("p_now", height = 430),
                       footer = textOutput("note"))),
    bs4TabItem("serie",
               bs4Card(width = 12, title = textOutput("title_series", inline = TRUE),
                       collapsible = FALSE, plotlyOutput("p_series", height = 430)))
  ))
)

server <- function(input, output, session) {
  s_uf   <- reactive(series %>% filter(uf == input$uf))
  s_year <- reactive(s_uf() %>% filter(ano == year_now))
  n_uf   <- reactive(nc$nowcast %>%
                       filter(uf == input$uf, epiyear(week_start) == year_now))
  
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
    bs4ValueBox(
      h3(if (nrow(l)) paste0(fmt(l$Median), " (", fmt(l$LI), " a ", fmt(l$LS), ")") else "–"),
      paste0("Estimados na ", week_lab(meta$last_week), " (IC 95%)"),
      icon = icon("chart-line"), color = "warning")
  })
  
  output$msg <- renderUI(if (nrow(n_uf()) == 0)
    p(class = "text-muted",
      paste0("Sem nowcasting para ", input$uf, ": menos de ", nc$min_cases,
             " casos na janela do modelo, ou o ajuste falhou. ",
             "O gráfico mostra só os casos notificados.")))
  
  output$p_now <- renderPlotly({
    s <- s_year(); n <- n_uf()
    validate(need(nrow(s) > 0, paste("Sem dados em", year_now)))
    p <- plot_ly()
    if (nrow(n) > 0) p <- p %>%
      add_ribbons(data = n, x = ~week_start, ymin = ~LI, ymax = ~LS, name = "IC 95%",
                  line = list(width = 0), fillcolor = "rgba(214,107,0,0.18)",
                  hoverinfo = "skip") %>%
      add_ribbons(data = n, x = ~week_start, ymin = ~LIb, ymax = ~LSb, name = "IC 50%",
                  line = list(width = 0), fillcolor = "rgba(214,107,0,0.35)",
                  hoverinfo = "skip") %>%
      add_trace(data = n, x = ~week_start, y = ~Median, type = "scatter",
                mode = "lines+markers", name = "Nowcasting (mediana)",
                line = list(color = "#d66b00", width = 2), marker = list(color = "#d66b00"),
                hoverinfo = "text",
                text = ~paste0(week_lab(week_start), "<br>Estimados: ", fmt(Median),
                               " (", fmt(LI), " a ", fmt(LS), ")"))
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
    ". Modelo: nowcaster (", toupper(nc$engine), "), atraso máximo de ", nc$Dmax,
    " semanas, janela de ", nc$wdw, " semanas."))
  
  output$p_series <- renderPlotly(
    plot_ly(s_uf(), x = ~week_start, y = ~casos, type = "scatter", mode = "lines",
            line = list(color = "#1f3a5f", width = 2), hoverinfo = "text",
            text = ~paste0(week_lab(week_start), "<br>Notificados: ", fmt(casos))) %>%
      layout(xaxis = list(title = "Início dos sintomas"),
             yaxis = list(title = "Casos", rangemode = "tozero")) %>%
      config(displaylogo = FALSE))
}

shinyApp(ui, server)