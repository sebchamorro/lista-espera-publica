# ============================================================
# app.R – Lista de Espera APS Constitución
#
# Dataset: data/processed/le_public_nt241.rds
#   Anonimizado conforme NT-241 MINSAL
#   Variables disponibles:
#     mes_registro | establecimiento_origen | establecimiento_destino
#     especialidad | grupo_edad | sexo | estratificacion
#     atendida | dias_espera
# ============================================================

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)       # replace_na
library(lubridate)
library(ggplot2)
library(DT)

# ─── 1. CARGA DE DATOS ───────────────────────────────────────
ruta_datos <- "data/processed/le_public_nt241.rds"

if (!file.exists(ruta_datos)) {
  stop("Archivo no encontrado: ", ruta_datos,
       "\nEjecutar primero 01_prepare_data.R")
}

le_app <- readRDS(ruta_datos) %>%
  mutate(
    mes_registro            = as.Date(mes_registro),
    establecimiento_origen  = as.character(establecimiento_origen),
    establecimiento_destino = as.character(establecimiento_destino),
    especialidad            = as.character(especialidad),
    grupo_edad              = factor(grupo_edad,
                                     levels = c("0-14","15-29","30-44",
                                                "45-59","60-74","75+",
                                                "Sin dato")),
    sexo                    = as.character(sexo),
    estratificacion         = as.character(estratificacion),
    atendida                = as.logical(atendida),
    dias_espera             = as.numeric(dias_espera)
  ) %>%
  # Reemplazar NA residuales
  mutate(
    sexo            = replace_na(sexo, "Sin dato"),
    estratificacion = replace_na(estratificacion, "Sin dato"),
    especialidad    = replace_na(especialidad, "Sin dato"),
    establecimiento_origen  = replace_na(establecimiento_origen, "Sin dato"),
    establecimiento_destino = replace_na(establecimiento_destino, "Sin dato")
  )

# Vector de meses disponibles con etiquetas en español
meses_disp  <- sort(unique(le_app$mes_registro))
mes_es      <- c("Ene","Feb","Mar","Abr","May","Jun",
                 "Jul","Ago","Sep","Oct","Nov","Dic")
meses_label <- paste(mes_es[lubridate::month(meses_disp)],
                     lubridate::year(meses_disp))
meses_opts  <- setNames(as.character(meses_disp), meses_label)

# ─── 2. UMBRAL NT-241 ────────────────────────────────────────
# NT-241 exige K ≥ 2 en el dataset publicado, pero el app permite
# combinar filtros que reducen N a 1 (re-identificación directa).
# Se usa K_MIN = 5 como umbral conservador para consultas en vivo.
K_MIN <- 5

MSG_K <- paste0(
  "⚠  Combinación de filtros demasiado específica: ",
  "menos de ", K_MIN, " registros visibles.\n",
  "Ajusta los filtros para cumplir con el umbral de privacidad NT-241."
)

# ─── 3. HELPERS ──────────────────────────────────────────────
# Vectorizada: funciona tanto en KPIs (escalar) como en geom_text (vector)
fmt_num <- function(x, digits = 0) {
  if (length(x) == 0) return(character(0))
  ifelse(
    is.na(x),
    "–",
    trimws(format(round(x, digits),
                  big.mark = ".", decimal.mark = ",",
                  nsmall = digits))
  )
}

fmt_pct <- function(x, digits = 1) {
  if (length(x) == 0 || all(is.na(x)) || is.nan(x)) return("–")
  paste0(fmt_num(100 * x, digits), " %")
}

safe_stat <- function(x, fun, ...) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  as.numeric(fun(x, ...))[1]
}

color_desam <- "#263E80"

# ─── 3. UI ───────────────────────────────────────────────────
addResourcePath("assets", "www")

ui <- page_sidebar(
  title = div(
    style = "display:flex; align-items:center; gap:16px; padding:4px 0;",
    tags$img(
      src    = "assets/logo.png",
      height = "52",
      style  = "background:rgba(255,255,255,.92); padding:6px;
                border-radius:10px; display:block;",
      alt    = "DESAM Constitución"
    ),
    div(
      div("Lista de Espera APS Constitución",
          style = "font-weight:700; font-size:22px;
                   line-height:1.1; color:white;"),
      div("Interconsultas médicas a nivel secundario · Datos abiertos NT-241",
          style = "font-size:12px; color:rgba(255,255,255,.82);
                   margin-top:4px;")
    )
  ),
  theme = bs_theme(
    version    = 5,
    bootswatch = "flatly",
    primary    = color_desam
  ),

  # ── Sidebar ──────────────────────────────────────────────
  sidebar = sidebar(
    width = 260,

    tags$small(tags$b("Período de registro")),
    selectInput(
      "mes_inicio", "Desde",
      choices  = meses_opts,
      selected = as.character(min(meses_disp))
    ),
    selectInput(
      "mes_fin", "Hasta",
      choices  = meses_opts,
      selected = as.character(max(meses_disp))
    ),

    selectizeInput(
      "origen", "Establecimiento de origen",
      choices  = sort(unique(le_app$establecimiento_origen)),
      selected = NULL, multiple = TRUE
    ),

    selectizeInput(
      "destino", "Establecimiento de destino",
      choices  = sort(unique(le_app$establecimiento_destino)),
      selected = NULL, multiple = TRUE
    ),

    selectizeInput(
      "especialidad", "Especialidad",
      choices  = sort(unique(le_app$especialidad)),
      selected = NULL, multiple = TRUE
    ),

    selectizeInput(
      "sexo", "Sexo",
      choices  = sort(unique(le_app$sexo)),
      selected = NULL, multiple = TRUE
    ),

    selectizeInput(
      "estrato", "Estratificación",
      choices  = sort(unique(le_app$estratificacion)),
      selected = NULL, multiple = TRUE
    ),

    checkboxGroupInput(
      "estado", "Estado",
      choices  = c("Atendidas" = "atendida",
                   "Pendientes" = "pendiente"),
      selected = c("atendida", "pendiente")
    ),

    sliderInput("top_n", "Top N", min = 5, max = 30, value = 10),

    hr(),
    tags$small(
      style = "color:#6c757d;",
      tags$b("Datos abiertos"), " — Anonimizados conforme ",
      tags$a("NT-241 MINSAL",
             href   = paste0("https://repositoriodeis.minsal.cl/",
                             "ContenidoSitioWeb2020/EstandaresNormativa/",
                             "Norma%20t%C3%A9cnica%20241%20de%20",
                             "anonimizaci%C3%B3n%20datos%20abiertos.pdf"),
             target = "_blank")
    )
  ),

  # ── CSS ──────────────────────────────────────────────────
  tags$style(HTML("
    .kpi-card {
      background: #f8f9fa;
      border-radius: 12px;
      padding: 16px 18px;
      border: 1px solid #dee2e6;
      height: 100%;
    }
    .kpi-label {
      font-size: 13px;
      color: #6c757d;
      margin-bottom: 6px;
    }
    .kpi-value {
      font-size: 32px;
      font-weight: 700;
      line-height: 1.1;
      color: #263E80;
    }
    .nt241-badge {
      background: #e7f0ff;
      border: 1px solid #c0d4f5;
      border-radius: 8px;
      padding: 8px 12px;
      font-size: 12px;
      color: #263E80;
      margin-bottom: 14px;
    }
  ")),

  # ── Tabs ─────────────────────────────────────────────────
  navset_tab(

    # ── Tab 1: Resumen ──────────────────────────────────────
    nav_panel(
      "Resumen",

      div(class = "nt241-badge",
          tags$b("🔒 Datos abiertos:"),
          " sin RUN, nombres ni diagnósticos. ",
          "Edad agregada en grupos. Fecha agregada a mes. ",
          "K-anonimidad ≥ 2 verificada (NT-241 MINSAL)."
      ),

      layout_column_wrap(
        width = 1/4,
        div(class = "kpi-card",
            div(class = "kpi-label", "Total IC"),
            div(class = "kpi-value", textOutput("kpi_total"))),
        div(class = "kpi-card",
            div(class = "kpi-label", "Atendidas"),
            div(class = "kpi-value", textOutput("kpi_atendidas"))),
        div(class = "kpi-card",
            div(class = "kpi-label", "Pendientes"),
            div(class = "kpi-value", textOutput("kpi_pendientes"))),
        div(class = "kpi-card",
            div(class = "kpi-label", "% atendidas"),
            div(class = "kpi-value", textOutput("kpi_pct_atendidas")))
      ),

      br(),

      layout_column_wrap(
        width = 1/3,
        div(class = "kpi-card",
            div(class = "kpi-label", "Mediana espera (días)"),
            div(class = "kpi-value", textOutput("kpi_mediana"))),
        div(class = "kpi-card",
            div(class = "kpi-label", "Promedio espera (días)"),
            div(class = "kpi-value", textOutput("kpi_promedio"))),
        div(class = "kpi-card",
            div(class = "kpi-label", "P75 espera (días)"),
            div(class = "kpi-value", textOutput("kpi_p75")))
      ),

      br(),

      card(
        card_header("Interconsultas por mes"),
        plotOutput("plot_serie_mensual", height = 300)
      ),

      br(),

      card(
        card_header("Estado de interconsultas"),
        plotOutput("plot_estado", height = 280)
      )
    ),

    # ── Tab 2: Especialidades ────────────────────────────────
    nav_panel(
      "Especialidades",
      card(
        card_header("Top especialidades por volumen"),
        plotOutput("plot_top_esp", height = 420)
      ),
      br(),
      card(
        card_header("Resumen por especialidad"),
        DTOutput("tabla_esp")
      )
    ),

    # ── Tab 3: Establecimientos ──────────────────────────────
    nav_panel(
      "Establecimientos",
      card(
        card_header("Top establecimientos de origen"),
        plotOutput("plot_top_origen", height = 340)
      ),
      br(),
      card(
        card_header("Top establecimientos de destino"),
        plotOutput("plot_top_destino", height = 340)
      ),
      br(),
      card(
        card_header("Resumen establecimientos"),
        DTOutput("tabla_estab")
      )
    ),

    # ── Tab 4: Demografía ────────────────────────────────────
    nav_panel(
      "Demografía",
      card(
        card_header("Grupo etario"),
        plotOutput("plot_edad", height = 300)
      ),
      br(),
      card(
        card_header("Sexo"),
        plotOutput("plot_sexo", height = 280)
      ),
      br(),
      card(
        card_header("Estratificación"),
        plotOutput("plot_estrato", height = 280)
      )
    )
  )
)

# ─── 4. SERVER ───────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Datos filtrados ────────────────────────────────────────
  datos_f <- reactive({
    req(input$mes_inicio, input$mes_fin)

    df <- le_app %>%
      filter(
        !is.na(mes_registro),
        mes_registro >= as.Date(input$mes_inicio),
        mes_registro <= as.Date(input$mes_fin)
      )

    if (length(input$origen) > 0)
      df <- df %>% filter(establecimiento_origen %in% input$origen)

    if (length(input$destino) > 0)
      df <- df %>% filter(establecimiento_destino %in% input$destino)

    if (length(input$especialidad) > 0)
      df <- df %>% filter(especialidad %in% input$especialidad)

    if (length(input$sexo) > 0)
      df <- df %>% filter(sexo %in% input$sexo)

    if (length(input$estrato) > 0)
      df <- df %>% filter(estratificacion %in% input$estrato)

    est <- if (is.null(input$estado)) character(0) else input$estado
    if (length(est) == 1 && est == "atendida")
      df <- df %>% filter(atendida)
    else if (length(est) == 1 && est == "pendiente")
      df <- df %>% filter(!atendida)
    else if (length(est) == 0)
      df <- df %>% slice(0)

    # ── Umbral NT-241: bloquear si N < K_MIN ──────────────────
    # Propaga a TODOS los outputs automáticamente.
    validate(need(nrow(df) >= K_MIN, MSG_K))

    df
  })

  # ── Resúmenes auxiliares ───────────────────────────────────
  res_esp <- reactive({
    req(nrow(datos_f()) > 0)
    datos_f() %>%
      group_by(especialidad) %>%
      summarise(
        N           = n(),
        Atendidas   = sum(atendida, na.rm = TRUE),
        Pendientes  = sum(!atendida, na.rm = TRUE),
        `% atend.`  = fmt_pct(mean(atendida, na.rm = TRUE)),
        `Mediana (d)`= {
          x <- safe_stat(dias_espera, median, na.rm = TRUE)
          if (is.na(x)) "–" else fmt_num(x, 1)
        },
        `P75 (d)`   = {
          x <- safe_stat(dias_espera, quantile,
                         probs = 0.75, na.rm = TRUE, names = FALSE)
          if (is.na(x)) "–" else fmt_num(x, 1)
        },
        .groups = "drop"
      ) %>%
      arrange(desc(N))
  })

  res_estab <- reactive({
    req(nrow(datos_f()) > 0)
    or <- datos_f() %>% count(establecimiento_origen,
                              name = "N origen")
    de <- datos_f() %>% count(establecimiento_destino,
                              name = "N destino")
    full_join(or, de,
              by = c("establecimiento_origen" = "establecimiento_destino")) %>%
      rename(Establecimiento = establecimiento_origen) %>%
      mutate(across(where(is.integer), ~replace_na(., 0L))) %>%
      arrange(desc(`N origen`))
  })

  # ── KPIs ──────────────────────────────────────────────────
  output$kpi_total     <- renderText(fmt_num(nrow(datos_f())))
  output$kpi_atendidas <- renderText(fmt_num(sum(datos_f()$atendida, na.rm = TRUE)))
  output$kpi_pendientes<- renderText(fmt_num(sum(!datos_f()$atendida, na.rm = TRUE)))
  output$kpi_pct_atendidas <- renderText(fmt_pct(mean(datos_f()$atendida, na.rm = TRUE)))

  output$kpi_mediana <- renderText({
    x <- safe_stat(datos_f()$dias_espera, median, na.rm = TRUE)
    if (is.na(x)) "–" else fmt_num(x, 1)
  })
  output$kpi_promedio <- renderText({
    x <- safe_stat(datos_f()$dias_espera, mean, na.rm = TRUE)
    if (is.na(x)) "–" else fmt_num(x, 1)
  })
  output$kpi_p75 <- renderText({
    x <- safe_stat(datos_f()$dias_espera, quantile,
                   probs = 0.75, na.rm = TRUE, names = FALSE)
    if (is.na(x)) "–" else fmt_num(x, 1)
  })

  # ── Gráficos: Resumen ─────────────────────────────────────
  output$plot_serie_mensual <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))

    # NT-241: suprimir meses donde N total (atendida+pendiente) < K_MIN.
    # Un mes con 1-2 puntos en la serie puede identificar a la persona
    # aunque el total filtrado sea >= K_MIN.
    serie <- datos_f() %>%
      count(mes_registro, atendida) %>%
      group_by(mes_registro) %>%
      mutate(n_mes = sum(n)) %>%
      ungroup() %>%
      filter(n_mes >= K_MIN) %>%          # suprimir meses pequeños
      mutate(Estado = if_else(atendida, "Atendida", "Pendiente"))

    validate(need(
      nrow(serie) > 0,
      "No hay meses con suficientes registros para mostrar (NT-241)."
    ))

    ggplot(serie, aes(mes_registro, n, color = Estado, group = Estado)) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.5) +
      scale_color_manual(values = c("Atendida"  = color_desam,
                                    "Pendiente" = "#e07b39")) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      labs(x = NULL, y = "N interconsultas", color = NULL,
           caption = paste0("Meses con N < ", K_MIN, " suprimidos (NT-241)")) +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_text(angle = 40, hjust = 1),
            legend.position = "top",
            plot.caption = element_text(color = "#6c757d", size = 9))
  })

  output$plot_estado <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(atendida) %>%
      mutate(Estado = if_else(atendida, "Atendidas", "Pendientes")) %>%
      ggplot(aes(Estado, n, fill = Estado)) +
      geom_col(width = 0.5, show.legend = FALSE) +
      geom_text(aes(label = fmt_num(n)), vjust = -0.4, size = 5,
                fontface = "bold") +
      scale_fill_manual(values = c("Atendidas"  = color_desam,
                                   "Pendientes" = "#e07b39")) +
      labs(x = NULL, y = "N") +
      theme_minimal(base_size = 12)
  })

  # ── Gráficos: Especialidades ──────────────────────────────
  output$plot_top_esp <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(especialidad, sort = TRUE) %>%
      slice_head(n = input$top_n) %>%
      mutate(especialidad = reorder(especialidad, n)) %>%
      ggplot(aes(especialidad, n)) +
      geom_col(fill = color_desam) +
      geom_text(aes(label = fmt_num(n)), hjust = -0.1, size = 3.5) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "N") +
      theme_minimal(base_size = 12)
  })

  output$tabla_esp <- renderDT({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datatable(res_esp(),
              rownames  = FALSE,
              options   = list(pageLength = 15, scrollX = TRUE))
  })

  # ── Gráficos: Establecimientos ────────────────────────────
  output$plot_top_origen <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(establecimiento_origen, sort = TRUE) %>%
      slice_head(n = input$top_n) %>%
      mutate(establecimiento_origen =
               reorder(establecimiento_origen, n)) %>%
      ggplot(aes(establecimiento_origen, n)) +
      geom_col(fill = color_desam) +
      geom_text(aes(label = fmt_num(n)), hjust = -0.1, size = 3.5) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "N") +
      theme_minimal(base_size = 12)
  })

  output$plot_top_destino <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(establecimiento_destino, sort = TRUE) %>%
      slice_head(n = input$top_n) %>%
      mutate(establecimiento_destino =
               reorder(establecimiento_destino, n)) %>%
      ggplot(aes(establecimiento_destino, n)) +
      geom_col(fill = color_desam) +
      geom_text(aes(label = fmt_num(n)), hjust = -0.1, size = 3.5) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "N") +
      theme_minimal(base_size = 12)
  })

  output$tabla_estab <- renderDT({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datatable(res_estab(),
              rownames = FALSE,
              options  = list(pageLength = 15, scrollX = TRUE))
  })

  # ── Gráficos: Demografía ──────────────────────────────────
  output$plot_edad <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(grupo_edad, .drop = FALSE) %>%
      ggplot(aes(grupo_edad, n)) +
      geom_col(fill = color_desam) +
      geom_text(aes(label = fmt_num(n)), vjust = -0.4, size = 4) +
      labs(x = "Grupo etario", y = "N") +
      theme_minimal(base_size = 12)
  })

  output$plot_sexo <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(sexo) %>%
      ggplot(aes(reorder(sexo, -n), n)) +
      geom_col(fill = color_desam) +
      geom_text(aes(label = fmt_num(n)), vjust = -0.4, size = 4) +
      labs(x = NULL, y = "N") +
      theme_minimal(base_size = 12)
  })

  output$plot_estrato <- renderPlot({
    validate(need(nrow(datos_f()) >= K_MIN, MSG_K))
    datos_f() %>%
      count(estratificacion, sort = TRUE) %>%
      mutate(estratificacion = reorder(estratificacion, n)) %>%
      ggplot(aes(estratificacion, n)) +
      geom_col(fill = color_desam) +
      geom_text(aes(label = fmt_num(n)), hjust = -0.1, size = 3.5) +
      coord_flip() +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(x = NULL, y = "N") +
      theme_minimal(base_size = 12)
  })
}

shinyApp(ui, server)
