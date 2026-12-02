# =====================================================================
# DASHBOARD GAPMINDER - PAC
# "¿Cuánto vale el ingreso para vivir más?"
# =====================================================================

# =====================================================================
# 0. LIBRERÍAS Y ESTABLECIMIENTO DE FUNCIONES
# =====================================================================

library(shiny)
library(bslib)
library(plotly)
library(DT)
source("funciones.R", encoding = "UTF-8")

tema_gg <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

interp <- function(...) div(class = "interp", ...)

tarjeta <- function(titulo, valor, detalle) {
  div(class = "card border-0 shadow-sm h-100",
      div(class = "card-body text-center",
          div(class = "text-muted small text-uppercase", titulo),
          div(class = "fs-2 fw-bold text-primary", valor),
          div(class = "small", detalle)))
}

anios_disp <- sort(unique(datos_base$year))

# =====================================================================
# 1. INTERFAZ DE USUARIO
# =====================================================================
ui <- fluidPage(
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  tags$head(tags$style(HTML("
    .nav-tabs .nav-link { font-size: .88rem; padding: .45rem .7rem; }
    .interp { background: #f4f8fb; border-left: 4px solid #30638E; padding: .6rem .9rem;
              margin: .7rem 0; border-radius: 4px; font-size: .92rem; }
    .well-sm { background: #f8f9fa; border-radius: 6px; padding: .8rem; margin-bottom: .8rem; }
  "))),
  titlePanel("¿Cuánto explica el ingreso la longevidad? Dashboard de desarrollo humano (Gapminder, 1952–2007)",
             windowTitle = "Dashboard Gapminder"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h5("Filtros globales"),
      checkboxGroupInput("continentes", "Continentes (aplican a todo el dashboard):",
                         choices = levels(datos_base$continente),
                         selected = levels(datos_base$continente)),
      hr(),
      sliderInput("corte", "Año de corte (gráficos de corte transversal):",
                  min = 1952, max = 2007, value = 2007, step = 5, sep = "",
                  animate = animationOptions(interval = 1800)),
      sliderInput("rango", "Rango de años (series temporales y comparaciones):",
                  min = 1952, max = 2007, value = c(1952, 2007), step = 5, sep = ""),
      helpText("El año de corte alimenta el gráfico de dona, la curva de Preston, el mapa, la ponderación por continente, el modelo de corte transversal y las tarjetas de desigualdad. ",
               "El rango de años alimenta las áreas apiladas, la descomposición, las trayectorias, los retrocesos, la convergencia, el modelo de panel y las series de desigualdad."),
      hr(),
      uiOutput("muestra")
    ),
    
    mainPanel(
      width = 9,
      tabsetPanel(
        id = "tabs",
        
        # ---------------------------------------------------------- Resumen
        tabPanel("Resumen", br(),
                 uiOutput("tarjetas"),
                 br(),
                 h4("Preguntas que aborda este dashboard"),
                 tags$ol(
                   tags$li(strong("Población: "), "¿cuántas personas residen efectivamente en países según su nivel de esperanza de vida y cómo evolucionó esa distribución?"),
                   tags$li(strong("Curva de Preston: "), "¿qué proporción de la longevidad se asocia al ingreso y qué países se ubican por encima o por debajo de lo que su ingreso predice?"),
                   tags$li(strong("Ingreso vs. otros factores: "), "en el avance entre dos fechas, ¿qué parte se asocia al crecimiento económico y qué parte a factores ajenos al ingreso?"),
                   tags$li(strong("Trayectorias: "), "¿cómo se desplazaron países específicos: a lo largo de la curva de Preston o desplazándola?"),
                   tags$li(strong("Retrocesos: "), "¿cuándo y dónde disminuyó la esperanza de vida entre cortes consecutivos?"),
                   tags$li(strong("Convergencia: "), "¿se reducen las brechas entre países y cómo cambia la respuesta al ponderar por población?"),
                   tags$li(strong("Mapa: "), "¿dónde se concentran los países que superan o quedan por debajo de lo que su ingreso predice?"),
                   tags$li(strong("Modelamiento: "), "¿qué asociaciones persisten al controlar por continente, tiempo y tamaño poblacional, y con qué limitaciones?"),
                   tags$li(strong("Desigualdad de ingreso: "), "¿cómo se reparte el PIB mundial entre continentes y países, y la brecha entre ricos y pobres se amplió o se redujo?")
                 ),
                 interp(strong("Alcance interpretativo. "),
                        "Los resultados y gráficos presentados corresponden a asociaciones observadas en 142 países y no deben interpretarse como efectos causales. ",
                        "La unidad de observación es el país-año y cada indicador declara explícitamente su denominador (número de países o población).")),
        
        # ------------------------------------------------------------ 1
        tabPanel("1 · Población", br(),
                 fluidRow(column(5, plotlyOutput("donut", height = "390px")),
                          column(7, plotlyOutput("area", height = "390px"))),
                 uiOutput("txt_poblacion")),
        
        # ------------------------------------------------------------ 2
        tabPanel("2 · Curva de Preston", br(),
                 fluidRow(column(7, plotlyOutput("preston", height = "450px")),
                          column(5, plotlyOutput("brechas", height = "450px"))),
                 fluidRow(column(4, sliderInput("n_res", "Países a mostrar en cada extremo de la brecha:",
                                                min = 3, max = 12, value = 7, step = 1)),
                          column(8, uiOutput("txt_preston"))),
                 hr(),
                 h5("¿Se desplaza la curva a lo largo del tiempo?"),
                 fluidRow(column(4, checkboxGroupInput("anios_curva", "Años a representar en las curvas:",
                                                       choices = anios_disp, selected = c(1952, 1977, 2007), inline = TRUE)),
                          column(8, plotlyOutput("curvas", height = "380px"))),
                 uiOutput("txt_curva")),
        
        # ------------------------------------------------------------ 3
        tabPanel("3 · Ingreso vs. otros factores", br(),
                 fluidRow(
                   column(3,
                          div(class = "well-sm",
                              radioButtons("criterio", "Criterio de ordenamiento de países:",
                                           choices = c("Mayor avance no asociado al ingreso" = "mejor",
                                                       "Mayor rezago frente a lo que su ingreso permitía" = "peor")),
                              sliderInput("n_dec", "Número de países a mostrar:", min = 5, max = 20, value = 10, step = 1),
                              checkboxInput("pond_dec", "Ponderar por población inicial en el resumen por continente", FALSE))),
                   column(9, plotlyOutput("decomp_paises", height = "470px"))),
                 fluidRow(column(6, plotlyOutput("decomp_cont", height = "360px")),
                          column(6, DTOutput("tab_decomp"))),
                 uiOutput("txt_decomp")),
        
        # ------------------------------------------------------------ 4
        tabPanel("4 · Trayectorias", br(),
                 selectizeInput("paises", "Países a comparar (máximo 8):",
                                choices = sort(unique(datos_base$country)),
                                selected = c("Peru", "China", "South Africa", "Rwanda", "Costa Rica"),
                                multiple = TRUE, options = list(maxItems = 8), width = "100%"),
                 plotlyOutput("trayectorias", height = "500px"),
                 uiOutput("txt_tray"),
                 DTOutput("tab_tray")),
        
        # ------------------------------------------------------------ 5
        tabPanel("5 · Retrocesos", br(),
                 fluidRow(column(4, sliderInput("n_caidas", "Número de caídas a mostrar:", min = 5, max = 25, value = 12, step = 1)),
                          column(8, uiOutput("txt_caidas"))),
                 fluidRow(column(7, plotlyOutput("caidas_top", height = "470px")),
                          column(5, plotlyOutput("caidas_tiempo", height = "470px"))),
                 h5("Detalle de todas las caídas con los filtros activos"),
                 DTOutput("tab_caidas")),
        
        # ------------------------------------------------------------ 6
        tabPanel("6 · Convergencia y ponderación", br(),
                 fluidRow(column(6, plotlyOutput("conv_media", height = "350px")),
                          column(6, plotlyOutput("conv_sd", height = "350px"))),
                 fluidRow(column(7, plotlyOutput("pond_cont", height = "370px")),
                          column(5, uiOutput("txt_pond")))),
        
        # ------------------------------------------------------------ 7
        tabPanel("7 · Mapa", br(),
                 selectInput("var_mapa", "Variable a mapear (año de corte):",
                             choices = c("Esperanza de vida (años)" = "lifeExp",
                                         "Brecha de Preston (años frente a lo esperado por ingreso)" = "brecha_preston",
                                         "PIB per cápita (escala log10)" = "log_pib"),
                             width = "100%"),
                 plotlyOutput("mapa", height = "520px"),
                 uiOutput("txt_mapa")),
        
        # ------------------------------------------------------------ 8
        tabPanel("8 · Modelamiento", br(),
                 div(class = "well-sm",
                     fluidRow(
                       column(4, radioButtons("base_modelo", "Fuente de datos del modelo:",
                                              choices = c("Corte transversal (año de corte)" = "corte",
                                                          "Panel (rango de años)" = "panel"))),
                       column(4, checkboxGroupInput("terminos", "Términos incluidos en el modelo:",
                                                    choices = c("log10 PIB per cápita" = "log_pib",
                                                                "Continente" = "continente",
                                                                "Tendencia temporal (solo panel)" = "anio",
                                                                "log10 población" = "log_pop",
                                                                "Interacción ingreso × continente" = "interaccion"),
                                                    selected = c("log_pib", "continente"))),
                       column(4, checkboxInput("robusto", "Errores estándar agrupados por país (solo panel)", TRUE),
                              helpText("En el panel cada país aparece varias veces: sin agrupar, los errores estándar se subestiman.")))),
                 uiOutput("txt_modelo"),
                 fluidRow(column(7, plotlyOutput("coef_plot", height = "340px")),
                          column(5, h5("Bondad de ajuste del modelo"), tableOutput("tab_metricas"),
                                 h5("Años asociados a duplicar el ingreso"), tableOutput("tab_efecto"))),
                 h5("Coeficientes (IC 95 %)"),
                 DTOutput("tab_coef"),
                 hr(),
                 h5("Diagnóstico de supuestos"),
                 fluidRow(column(6, plotlyOutput("diag_res", height = "340px")),
                          column(6, plotlyOutput("diag_qq", height = "340px"))),
                 hr(),
                 h5("¿Mejora el ajuste al añadir términos? (modelos anidados con los datos seleccionados)"),
                 DTOutput("tab_comp"),
                 hr(),
                 h5("Simulador: esperanza de vida consistente con un ingreso dado"),
                 fluidRow(column(3, numericInput("sim_ingreso", "PIB per cápita (US$):", value = 5000, min = 200, max = 120000, step = 500)),
                          column(3, selectInput("sim_cont", "Continente:", choices = levels(datos_base$continente), selected = "América")),
                          column(3, sliderInput("sim_anio", "Año:", min = 1952, max = 2007, value = 2007, step = 5, sep = ""))),
                 uiOutput("sim")),
        
        # ------------------------------------------------------------ 9
        tabPanel("9 · Desigualdad de ingreso", br(),
                 uiOutput("tarjetas_desig"),
                 br(),
                 div(class = "well-sm",
                     fluidRow(
                       column(4, sliderInput("pct_ext", "Tamaño de los extremos (más ricos vs. más pobres):",
                                             min = 5, max = 25, value = 10, step = 5, post = " %")),
                       column(8, checkboxGroupInput("anios_lorenz", "Años a representar en la curva de Lorenz:",
                                                    choices = anios_disp, selected = c(1952, 2007), inline = TRUE)))),
                 fluidRow(column(6, plotlyOutput("pib_cont", height = "390px")),
                          column(6, plotlyOutput("gini_serie", height = "390px"))),
                 fluidRow(column(6, plotlyOutput("lorenz", height = "420px")),
                          column(6, plotlyOutput("ratio_serie", height = "420px"))),
                 uiOutput("txt_desig")),
        
        # ------------------------------------------------------------ Datos
        tabPanel("Datos y método", br(),
                 h4("Diccionario de variables"),
                 DTOutput("tab_dicc"),
                 br(),
                 interp(strong("Cobertura y limitaciones. "), "142 países, 12 cortes quinquenales (1952–2007), 1 704 observaciones país-año. ",
                        "Los valores anteriores a las encuestas modernas provienen de reconstrucciones históricas; se recomienda interpretar diferencias pequeñas con cautela."),
                 h4("Datos filtrados (rango de años y continentes)"),
                 downloadButton("descarga", "Descargar CSV"),
                 br(), br(),
                 DTOutput("tab_datos"))
      )
    )
  )
)

# =====================================================================
# 2. LÓGICA DEL SERVIDOR
# =====================================================================
server <- function(input, output, session) {
  datos_cont <- reactive({
    validate(need(length(input$continentes) > 0, "Selecciona al menos un continente."))
    datos_base %>% filter(continente %in% input$continentes)
  })
  datos_corte <- reactive(datos_cont() %>% filter(year == input$corte))
  datos_rango <- reactive(datos_cont() %>% filter(year >= input$rango[1], year <= input$rango[2]))
  
  rango_valido <- function() {
    validate(need(input$rango[1] < input$rango[2],
                  "El rango de años debe abarcar al menos dos cortes distintos."))
  }
  
  # Muestra activa:
  output$muestra <- renderUI({
    d <- datos_corte()
    r <- datos_rango()
    div(class = "small text-muted",
        HTML(sprintf("<b>Muestra de corte (%d):</b> %d países, %s.<br><b>Serie temporal:</b> %d–%d, %d observaciones país-año.",
                     input$corte, n_distinct(d$country), fmt_pob(sum(d$pop)),
                     input$rango[1], input$rango[2], nrow(r))))
  })
  
  # ------------------------------------------------------------------
  # Resumen
  # ------------------------------------------------------------------
  output$tarjetas <- renderUI({
    d <- datos_corte()
    validate(need(nrow(d) >= 3, "La muestra tiene muy pocos países."))
    b <- coef(lm(lifeExp ~ log_pib, data = d))[["log_pib"]]
    lw <- weighted.mean(d$lifeExp, d$pop)
    ls <- mean(d$lifeExp)
    p60 <- sum(d$pop[d$lifeExp < 60]) / sum(d$pop)
    fluidRow(
      column(3, tarjeta("Muestra", paste(nrow(d), "países"), paste(fmt_pob(sum(d$pop)), "en", input$corte))),
      column(3, tarjeta("Esperanza de vida", sprintf("%.1f años", lw),
                        sprintf("ponderada por población (media simple: %.1f)", ls))),
      column(3, tarjeta("Población en países < 60 años", percent(p60, accuracy = 0.1),
                        "del total de habitantes de la muestra")),
      column(3, tarjeta("Duplicar el ingreso", sprintf("%+.1f años", b * log10(2)),
                        "asociación transversal, no causal"))
    )
  })
  
  # ------------------------------------------------------------------
  # 1 · Población por tramo de esperanza de vida
  # ------------------------------------------------------------------
  output$donut <- renderPlotly({
    d <- datos_corte() %>%
      group_by(tramo_vida) %>%
      summarise(pob = sum(pop), paises = n(), .groups = "drop")
    
    plot_ly(d, labels = ~tramo_vida, values = ~pob, type = "pie",
            hole = 0.55,
            sort = FALSE,
            domain = list(x = c(0, 1), y = c(0.02, 0.84)), # Reserva el 16% superior para el título y etiquetas altas
            textinfo = "label+percent",
            textposition = "auto",
            insidetextorientation = "radial",
            hovertemplate = "%{label}<br>%{value:,.0f} habitantes<br>%{percent}<extra></extra>",
            marker = list(colors = unname(colores_tramo[as.character(d$tramo_vida)]))) %>%
      layout(
        title = list(
          text = paste0("Distribución de la población por tramo de esperanza de vida, ", input$corte),
          y = 0.96,
          yanchor = "top"
        ),
        margin = list(t = 70, b = 20, l = 20, r = 20),
        showlegend = FALSE
      )
  })
  
  output$area <- renderPlotly({
    d0 <- datos_rango() %>%
      group_by(year, tramo_vida) %>%
      summarise(pob = sum(pop), .groups = "drop")
    rejilla <- expand_grid(year = sort(unique(d0$year)),
                           tramo_vida = factor(etiquetas_tramo, levels = etiquetas_tramo))
    d <- rejilla %>%
      left_join(d0, by = c("year", "tramo_vida")) %>%
      mutate(pob = coalesce(pob, 0)) %>%
      group_by(year) %>%
      mutate(pct = pob / sum(pob)) %>%
      ungroup()
    p <- ggplot(d, aes(year, pct, fill = tramo_vida,
                       text = paste0(year, "<br>", tramo_vida, ": ", percent(pct, accuracy = 0.1)))) +
      geom_area(aes(group = tramo_vida), colour = "white", linewidth = 0.2) +
      scale_y_continuous(labels = percent) +
      scale_fill_manual(values = colores_tramo, name = NULL) +
      labs(title = "Composición de la población por tramo de esperanza de vida", x = NULL, y = "% de la población de la muestra") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.15))
  })
  
  output$txt_poblacion <- renderUI({
    rango_valido()
    r <- datos_rango() %>%
      mutate(bajo = lifeExp < 60) %>%
      group_by(year) %>%
      summarise(p = sum(pop[bajo]) / sum(pop), .groups = "drop")
    interp(strong("Interpretación. "),
           sprintf("En %d, el %s de la población de la muestra residía en países con esperanza de vida inferior a 60 años; en %d, el %s. ",
                   input$rango[1], percent(r$p[r$year == input$rango[1]], accuracy = 0.1),
                   input$rango[2], percent(r$p[r$year == input$rango[2]], accuracy = 0.1)),
           "El gráfico de dona cuenta personas y no países: un país pequeño y uno muy poblado tienen pesos distintos, por lo que la imagen puede diferir sustancialmente de la que se obtiene contando países.")
  })
  
  # ------------------------------------------------------------------
  # 2 · Curva de Preston
  # ------------------------------------------------------------------
  output$preston <- renderPlotly({
    d <- datos_corte()
    validate(need(nrow(d) >= 3, "La muestra tiene muy pocos países."))
    p <- ggplot(d, aes(gdpPercap, lifeExp, size = pop, colour = continente,
                       text = paste0("<b>", country, "</b><br>", continente,
                                     "<br>PIB per cápita: US$ ", comma(round(gdpPercap)),
                                     "<br>Esperanza de vida: ", round(lifeExp, 1), " años",
                                     "<br>Población: ", comma(pop),
                                     "<br>Brecha de Preston: ", sprintf("%+.1f", brecha_preston), " años"))) +
      geom_point(alpha = 0.75) +
      geom_smooth(data = d, mapping = aes(x = gdpPercap, y = lifeExp), method = "lm", formula = y ~ x,
                  se = FALSE, inherit.aes = FALSE, colour = "grey25", linetype = "dashed", linewidth = 0.7) +
      scale_x_log10(labels = dollar) +
      scale_size(range = c(1.5, 14), guide = "none") +
      scale_colour_manual(values = paleta_cont, name = NULL) +
      labs(title = paste0("Relación entre\n ingreso y longevidad, ", input$corte, " (tamaño = población)"),
           x = "PIB per cápita (escala logarítmica)", y = "Esperanza de vida (años)") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$brechas <- renderPlotly({
    d <- datos_corte()
    validate(need(nrow(d) >= 3, "La muestra tiene muy pocos países."))
    n <- min(input$n_res, floor(nrow(d) / 2))
    sel <- bind_rows(slice_max(d, brecha_preston, n = n, with_ties = FALSE),
                     slice_min(d, brecha_preston, n = n, with_ties = FALSE)) %>%
      distinct(country, .keep_all = TRUE) %>%
      mutate(sobre = brecha_preston > 0,
             country = reorder(country, brecha_preston))
    p <- ggplot(sel, aes(country, brecha_preston, fill = sobre,
                         text = paste0("<b>", country, "</b><br>Observada: ", round(lifeExp, 1),
                                       " años<br>Esperada por ingreso: ", round(esperada_preston, 1),
                                       " años<br>Brecha: ", sprintf("%+.1f", brecha_preston), " años"))) +
      geom_col(show.legend = FALSE) +
      coord_flip() +
      scale_fill_manual(values = c("TRUE" = "#2166AC", "FALSE" = "#B2182B")) +
      labs(title = "Esperanza de vida según\n predición del ingreso",
           x = NULL, y = "Brecha de Preston (años)") +
      tema_gg
    ggplotly(p, tooltip = "text")
  })
  
  output$txt_preston <- renderUI({
    d <- datos_corte()
    validate(need(nrow(d) >= 3, "La muestra tiene muy pocos países."))
    m <- lm(lifeExp ~ log_pib, data = d)
    interp(strong("Interpretación. "),
           sprintf("En %d, en esta muestra, cada duplicación del PIB per cápita se asocia con %+.1f años adicionales de esperanza de vida (R² = %.2f, n = %d). ",
                   input$corte, coef(m)[["log_pib"]] * log10(2), summary(m)$r.squared, nrow(d)),
           "La relación es cóncava: un mismo incremento absoluto de ingreso produce mayores retornos en salud en países de ingreso bajo. ",
           "Las barras muestran la brecha frente a la curva ajustada con los 142 países: allí se identifican los casos que el ingreso no explica (políticas sanitarias eficaces, epidemias o conflictos).")
  })
  
  output$curvas <- renderPlotly({
    anios <- sort(as.numeric(input$anios_curva))
    validate(need(length(anios) >= 2, "Selecciona al menos dos años para comparar las curvas."))
    d <- datos_cont() %>% filter(year %in% anios) %>% mutate(anio = factor(year))
    validate(need(n_distinct(d$country) >= 3, "La muestra tiene muy pocos países."))
    p <- ggplot(d, aes(gdpPercap, lifeExp, colour = anio)) +
      geom_point(alpha = 0.2, size = 1) +
      geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 1.1) +
      scale_x_log10(labels = dollar) +
      scale_colour_viridis_d(end = 0.85, name = "Año") +
      labs(title = "Curva ingreso–longevidad en distintos años",
           x = "PIB per cápita (escala logarítmica)", y = "Esperanza de vida (años)") +
      tema_gg
    ggplotly(p) %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$txt_curva <- renderUI({
    anios <- sort(as.numeric(input$anios_curva))
    validate(need(length(anios) >= 2, "Selecciona al menos dos años."))
    d <- datos_cont()
    validate(need(n_distinct(d$country) >= 3, "La muestra tiene muy pocos países."))
    a1 <- min(anios); a2 <- max(anios)
    m1 <- lm(lifeExp ~ log_pib, data = filter(d, year == a1))
    m2 <- lm(lifeExp ~ log_pib, data = filter(d, year == a2))
    ing <- c(1000, 5000, 20000)
    nd <- tibble(log_pib = log10(ing))
    p1 <- predict(m1, nd); p2 <- predict(m2, nd)
    items <- lapply(seq_along(ing), function(i) {
      tags$li(sprintf("Con un PIB per cápita de US$ %s, la curva de %d predice %.1f años y la de %d, %.1f: una diferencia de %+.1f años con el mismo ingreso.",
                      formatC(ing[i], big.mark = ",", format = "d"), a1, p1[i], a2, p2[i], p2[i] - p1[i]))
    })
    interp(strong("Interpretación. "),
           "Si el ingreso fuese el único determinante, las curvas coincidirían. Que se desplacen hacia arriba indica que, con el mismo poder adquisitivo, hoy se vive más años: ",
           "difusión de vacunas, antibióticos, saneamiento y conocimiento sanitario (hipótesis plausible, no demostrada por estos datos).",
           tags$ul(items))
  })
  
  # ------------------------------------------------------------------
  # 3 · Descomposición ingreso vs. otros factores
  # ------------------------------------------------------------------
  decomp <- reactive({
    rango_valido()
    descomponer(input$rango[1], input$rango[2]) %>% filter(continente %in% input$continentes)
  })
  
  output$decomp_paises <- renderPlotly({
    d <- decomp()
    n <- min(input$n_dec, nrow(d))
    sel <- if (input$criterio == "mejor") slice_max(d, efecto_otros, n = n, with_ties = FALSE)
    else slice_min(d, efecto_otros, n = n, with_ties = FALSE)
    orden <- sel %>% arrange(efecto_otros) %>% pull(country)
    l <- sel %>%
      select(country, continente, delta_vida, efecto_ingreso, efecto_otros) %>%
      pivot_longer(c(efecto_ingreso, efecto_otros), names_to = "componente", values_to = "anios") %>%
      mutate(componente = ifelse(componente == "efecto_ingreso", "Asociado al ingreso", "Otros factores"),
             country = factor(country, levels = orden))
    p <- ggplot(l, aes(country, anios, fill = componente,
                       text = paste0("<b>", country, "</b><br>", componente, ": ", sprintf("%+.1f", anios),
                                     " años<br>Cambio total: ", sprintf("%+.1f", delta_vida), " años"))) +
      geom_col() +
      geom_hline(yintercept = 0) +
      coord_flip() +
      scale_fill_manual(values = c("Asociado al ingreso" = "#EDAE49", "Otros factores" = "#30638E"), name = NULL) +
      labs(title = sprintf("Cambio en esperanza de vida %d–%d:\n contribución del ingreso vs. otros factores", input$rango[1], input$rango[2]),
           x = NULL, y = "Años de esperanza de vida") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.15))
  })
  
  decomp_cont <- reactive({
    d <- decomp()
    pond <- isTRUE(input$pond_dec)
    d %>%
      group_by(continente) %>%
      summarise(n = n(),
                total = if (pond) weighted.mean(delta_vida, pop_ini) else mean(delta_vida),
                ingreso = if (pond) weighted.mean(efecto_ingreso, pop_ini) else mean(efecto_ingreso),
                otros = if (pond) weighted.mean(efecto_otros, pop_ini) else mean(efecto_otros),
                .groups = "drop")
  })
  
  output$decomp_cont <- renderPlotly({
    l <- decomp_cont() %>%
      pivot_longer(c(ingreso, otros), names_to = "componente", values_to = "anios") %>%
      mutate(componente = ifelse(componente == "ingreso", "Asociado al ingreso", "Otros factores"))
    p <- ggplot(l, aes(continente, anios, fill = componente,
                       text = paste0(continente, "<br>", componente, ": ", sprintf("%+.1f", anios), " años"))) +
      geom_col() +
      geom_hline(yintercept = 0) +
      scale_fill_manual(values = c("Asociado al ingreso" = "#EDAE49", "Otros factores" = "#30638E"), name = NULL) +
      labs(title = paste0("Resumen por continente (", ifelse(isTRUE(input$pond_dec), "ponderado por población", "media simple"), ")"),
           x = NULL, y = "Años de esperanza de vida") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$tab_decomp <- renderDT({
    d <- decomp_cont() %>%
      transmute(Continente = continente, Países = n,
                `Cambio total` = round(total, 1), `Vía ingreso` = round(ingreso, 1),
                `Otros factores` = round(otros, 1),
                `% vía ingreso` = round(100 * ingreso / total, 0))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 6))
  })
  
  output$txt_decomp <- renderUI({
    d <- decomp()
    validate(need(nrow(d) > 0, "No hay países con los filtros actuales."))
    b <- d$b_base[1]
    tot <- mean(d$delta_vida); ing <- mean(d$efecto_ingreso)
    interp(strong("Metodología. "),
           sprintf("Con la curva de %d, un incremento de diez veces en el ingreso se asocia con %.1f años adicionales de vida. ", input$rango[1], b),
           "Para cada país: efecto ingreso = pendiente × cambio en log10(PIB); otros factores = cambio observado − efecto ingreso. ",
           strong("Interpretación. "),
           sprintf("En promedio, los países seleccionados ganaron %.1f años; solo %.1f (%s) se asocian al crecimiento del ingreso. ",
                   tot, ing, percent(ing / tot, accuracy = 1)),
           "Un valor negativo en 'otros factores' identifica países que, aun creciendo económicamente, perdieron terreno por causas ajenas al ingreso. ",
           "Se trata de una descomposición descriptiva: la pendiente transversal no equivale a un efecto causal del ingreso.")
  })
  
  # ------------------------------------------------------------------
  # 4 · Trayectorias
  # ------------------------------------------------------------------
  output$trayectorias <- renderPlotly({
    rango_valido()
    validate(need(length(input$paises) > 0, "Selecciona al menos un país."))
    d <- datos_base %>%
      filter(country %in% input$paises, year >= input$rango[1], year <= input$rango[2]) %>%
      arrange(country, year)
    ref <- datos_base %>% filter(year %in% c(input$rango[1], input$rango[2])) %>% mutate(anio_ref = factor(year))
    p <- ggplot() +
      geom_smooth(data = ref, aes(gdpPercap, lifeExp, linetype = anio_ref), method = "lm", formula = y ~ x,
                  se = FALSE, colour = "grey55", linewidth = 0.6) +
      geom_path(data = d, aes(gdpPercap, lifeExp, colour = country, group = country), linewidth = 0.9) +
      geom_point(data = d, aes(gdpPercap, lifeExp, colour = country,
                               text = paste0("<b>", country, "</b> (", year, ")<br>PIB per cápita: US$ ", comma(round(gdpPercap)),
                                             "<br>Esperanza de vida: ", round(lifeExp, 1), " años",
                                             "<br>Brecha de Preston: ", sprintf("%+.1f", brecha_preston), " años")),
                 size = 2.3) +
      scale_x_log10(labels = dollar) +
      labs(title = "Trayectorias ingreso–longevidad (líneas grises: curva de los 142 países)",
           x = "PIB per cápita (escala logarítmica)", y = "Esperanza de vida (años)",
           colour = NULL, linetype = "Curva del año") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$tab_tray <- renderDT({
    rango_valido()
    req(length(input$paises) > 0)
    a <- datos_base %>% filter(country %in% input$paises, year == input$rango[1])
    b <- datos_base %>% filter(country %in% input$paises, year == input$rango[2])
    d <- inner_join(a, b, by = "country", suffix = c("_i", "_f")) %>%
      transmute(País = country,
                `Esperanza inicial` = round(lifeExp_i, 1),
                `Esperanza final` = round(lifeExp_f, 1),
                `Multiplicador de ingreso` = round(gdpPercap_f / gdpPercap_i, 2),
                `Brecha inicial` = round(brecha_preston_i, 1),
                `Brecha final` = round(brecha_preston_f, 1),
                `Cambio de brecha` = round(brecha_preston_f - brecha_preston_i, 1))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 8))
  })
  
  output$txt_tray <- renderUI({
    interp(strong("Interpretación. "),
           "Un país que se desplaza hacia la derecha sin ascender respecto de la curva solo creció económicamente; uno que asciende sin moverse a la derecha mejoró su salud sin crecer; ",
           "uno que desciende lo hizo por factores ajenos al ingreso. La tabla resume el cambio de la brecha de Preston: un valor positivo indica que el país ganó terreno frente a lo que su ingreso predecía.")
  })
  
  # ------------------------------------------------------------------
  # 5 · Retrocesos
  # ------------------------------------------------------------------
  caidas <- reactive({
    rango_valido()
    caidas_base %>%
      filter(continente %in% input$continentes, anio_ini >= input$rango[1], year <= input$rango[2])
  })
  
  output$txt_caidas <- renderUI({
    d <- caidas()
    validate(need(nrow(d) > 0, "No hay retrocesos con los filtros actuales."))
    peor <- slice_min(d, cambio, n = 1, with_ties = FALSE)
    por_cont <- count(d, continente, sort = TRUE)
    interp(strong("Interpretación. "),
           sprintf("Se registran %d caídas en %d países. La más severa: %s (%s), con una disminución de %.1f años. El continente con más episodios: %s (%d). ",
                   nrow(d), n_distinct(d$country), peor$country, peor$periodo, peor$cambio, por_cont$continente[1], por_cont$n[1]),
           "Las caídas son excepciones dentro de una tendencia general de mejora; su agrupamiento temporal sugiere shocks comunes (por ejemplo, epidemias o conflictos), que deben verificarse con fuentes históricas.")
  })
  
  output$caidas_top <- renderPlotly({
    d <- caidas()
    validate(need(nrow(d) > 0, "No hay retrocesos con los filtros actuales."))
    d <- d %>%
      slice_min(cambio, n = input$n_caidas, with_ties = FALSE) %>%
      mutate(etiqueta = reorder(paste0(country, " (", periodo, ")"), -cambio))
    p <- ggplot(d, aes(etiqueta, cambio, fill = continente,
                       text = paste0("<b>", country, "</b><br>", periodo, "<br>De ", round(le_ini, 1), " a ",
                                     round(lifeExp, 1), " años (", sprintf("%+.1f", cambio), ")"))) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = paleta_cont, name = NULL) +
      labs(title = "Mayores caídas de la esperanza\n de vida entre cortes consecutivos", x = NULL, y = "Cambio (años)") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.15))
  })
  
  output$caidas_tiempo <- renderPlotly({
    d <- caidas()
    validate(need(nrow(d) > 0, "No hay retrocesos con los filtros actuales."))
    d <- count(d, periodo, continente)
    p <- ggplot(d, aes(periodo, n, fill = continente,
                       text = paste0(periodo, "<br>", continente, ": ", n, " países"))) +
      geom_col() +
      scale_fill_manual(values = paleta_cont, name = NULL) +
      labs(title = "Distribución temporal de los retrocesos:\n países con caída por periodo", x = NULL, y = "Número de países") +
      tema_gg +
      theme(axis.text.x = element_text(angle = 60, hjust = 1))
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.3))
  })
  
  output$tab_caidas <- renderDT({
    d <- caidas() %>%
      arrange(cambio) %>%
      transmute(País = country, Continente = continente, Periodo = periodo,
                `Esperanza inicial` = round(le_ini, 1), `Esperanza final` = round(lifeExp, 1),
                Cambio = round(cambio, 1))
    datatable(d, rownames = FALSE, options = list(pageLength = 8, dom = "ftip"))
  })
  
  # ------------------------------------------------------------------
  # 6 · Convergencia y ponderación
  # ------------------------------------------------------------------
  resumen_serie <- reactive({
    rango_valido()
    resumen_ponderado(datos_rango())
  })
  
  output$conv_media <- renderPlotly({
    l <- resumen_serie() %>%
      select(year, media_simple, media_pond) %>%
      pivot_longer(-year, names_to = "tipo", values_to = "v") %>%
      mutate(tipo = ifelse(tipo == "media_simple", lab_simple, lab_pond))
    p <- ggplot(l, aes(year, v, colour = tipo, group = tipo,
                       text = paste0(year, "<br>", tipo, ": ", round(v, 1), " años"))) +
      geom_line(linewidth = 1) + geom_point() +
      scale_colour_manual(values = col_tipo, name = NULL) +
      labs(title = "Evolución de la esperanza de vida media", x = NULL, y = "Años") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$conv_sd <- renderPlotly({
    l <- resumen_serie() %>%
      select(year, sd_simple, sd_pond) %>%
      pivot_longer(-year, names_to = "tipo", values_to = "v") %>%
      mutate(tipo = ifelse(tipo == "sd_simple", lab_simple, lab_pond))
    p <- ggplot(l, aes(year, v, colour = tipo, group = tipo,
                       text = paste0(year, "<br>", tipo, ": ", round(v, 1), " años"))) +
      geom_line(linewidth = 1) + geom_point() +
      scale_colour_manual(values = col_tipo, name = NULL) +
      labs(title = "Dispersión entre países (desviación estándar):\n ¿convergencia?", x = NULL, y = "Años") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  pond_cont_datos <- reactive({
    datos_corte() %>%
      group_by(continente) %>%
      summarise(simple = mean(lifeExp), pond = weighted.mean(lifeExp, pop),
                n = n(), poblacion = sum(pop), .groups = "drop") %>%
      mutate(dif = pond - simple)
  })
  
  output$pond_cont <- renderPlotly({
    l <- pond_cont_datos() %>%
      select(continente, simple, pond) %>%
      pivot_longer(c(simple, pond), names_to = "tipo", values_to = "v") %>%
      mutate(tipo = ifelse(tipo == "simple", lab_simple, lab_pond))
    p <- ggplot(l, aes(continente, v, fill = tipo,
                       text = paste0(continente, "<br>", tipo, ": ", round(v, 1), " años"))) +
      geom_col(position = "dodge") +
      scale_fill_manual(values = col_tipo, name = NULL) +
      labs(title = paste0("Efecto de la ponderación por población (", input$corte, ")"),
           x = NULL, y = "Esperanza de vida media (años)") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$txt_pond <- renderUI({
    d <- pond_cont_datos()
    glob <- resumen_ponderado(datos_corte())
    mayor <- slice_max(d, abs(dif), n = 1, with_ties = FALSE)
    interp(strong("Interpretación de la ponderación. "),
           sprintf("En %d la media simple de la muestra es %.1f años y la ponderada por población, %.1f (diferencia: %+.1f). ",
                   input$corte, glob$media_simple, glob$media_pond, glob$media_pond - glob$media_simple),
           sprintf("La mayor diferencia se observa en %s (%+.1f años), porque unos pocos países muy poblados concentran una fracción importante de sus habitantes. ",
                   mayor$continente, mayor$dif),
           "La media simple responde '¿cómo le va al país típico?'; la ponderada, '¿cómo le va a la persona típica?'. Son preguntas distintas y ambas deben declararse explícitamente.")
  })
  
  # ------------------------------------------------------------------
  # 7 · Mapa
  # ------------------------------------------------------------------
  output$mapa <- renderPlotly({
    d <- datos_corte() %>% filter(!is.na(iso_alpha))
    validate(need(nrow(d) > 0, "No hay países con código ISO en la muestra."))
    v <- input$var_mapa
    etiqueta <- c(lifeExp = "Años", brecha_preston = "Años vs. esperado", log_pib = "log10 US$")[[v]]
    d$z <- d[[v]]
    d$hover <- paste0("<b>", d$country, "</b><br>Esperanza de vida: ", round(d$lifeExp, 1),
                      " años<br>PIB per cápita: US$ ", comma(round(d$gdpPercap)),
                      "<br>Brecha de Preston: ", sprintf("%+.1f", d$brecha_preston), " años")
    if (v == "brecha_preston") {
      lim <- max(abs(d$z))
      zr <- c(-lim, lim)
      cs <- "RdBu"; invertir <- TRUE     # en plotly "RdBu" va de azul (bajo) a rojo (alto): se invierte
    } else {
      zr <- range(d$z)
      cs <- list(
        list(0, "#D73027"),     # Rojo (valores bajos)
        list(0.5, "#FFB90F"),   # darkgoldenrod1 (valores medios)
        list(1, "#228B22")      # forestgreen (valores altos)
      )
      invertir <- FALSE
    }
    plot_ly(d, type = "choropleth", locations = ~iso_alpha, z = ~z, text = ~hover, hoverinfo = "text",
            colorscale = cs, reversescale = invertir, zmin = zr[1], zmax = zr[2],
            marker = list(line = list(color = "white", width = 0.4)),
            colorbar = list(title = etiqueta)) %>%
      layout(geo = list(showframe = FALSE, showcoastlines = FALSE,
                        projection = list(type = "natural earth")),
             margin = list(l = 0, r = 0, t = 10, b = 0))
  })
  
  
  output$txt_mapa <- renderUI({
    interp(strong("Interpretación. "),
           "Al mapear la brecha de Preston, el mapa deja de mostrar simplemente 'países ricos y pobres' y revela países que rinden por encima (azul) o por debajo (rojo) de lo que su ingreso predice. ",
           "Los países sin código ISO en la base de datos no aparecen representados en el mapa.")
  })
  
  # ------------------------------------------------------------------
  # 8 · Modelamiento
  # ------------------------------------------------------------------
  es_panel <- reactive(input$base_modelo == "panel")
  datos_modelo <- reactive({
    if (es_panel()) { rango_valido(); datos_rango() } else datos_corte()
  })
  
  ajuste <- reactive({
    d <- droplevels(datos_modelo())
    validate(need(nrow(d) >= 15, "Hay muy pocas observaciones para ajustar el modelo; amplía la selección de continentes o de años."))
    t <- terminos_modelo(input$terminos, d, es_panel())
    validate(need(length(t) > 0, "Selecciona al menos un término para el modelo."))
    list(m = ajustar_modelo(d, t), d = d, t = t, robusto = es_panel() && isTRUE(input$robusto))
  })
  
  coefs <- reactive({
    a <- ajuste()
    tabla_coef(a$m, a$d, a$robusto)
  })
  
  output$txt_modelo <- renderUI({
    a <- ajuste()
    mt <- metricas_modelo(a$m)
    tc <- coefs()
    usados <- paste(unname(etiquetas_term[a$t]), collapse = ", ")
    msg <- NULL
    if ("log_pib" %in% a$t && !("log_pib:continente" %in% a$t)) {
      f <- tc[tc$termino == "log_pib", ]
      k <- log10(2)
      msg <- sprintf("Duplicar el PIB per cápita se asocia con %+.1f años de esperanza de vida (IC 95 %%: %+.1f a %+.1f), manteniendo constantes los demás términos del modelo. ",
                     f$estimate * k, f$low * k, f$high * k)
    }
    interp(strong("Modelo estimado: "), sprintf("esperanza de vida ~ %s. ", usados),
           sprintf("Datos: %s (n = %d). R² ajustado = %.2f; RMSE = %.1f años. ",
                   ifelse(es_panel(), "panel", paste("corte", input$corte)), mt$n, mt$R2_aj, mt$RMSE),
           msg,
           ifelse(a$robusto, "Errores estándar agrupados por país. ", ""),
           "Los términos que no aplican a los datos seleccionados (por ejemplo, tendencia temporal en un corte transversal) se omiten automáticamente. ",
           "El modelo describe una asociación dentro del rango observado y no debe interpretarse como un efecto causal.")
  })
  
  output$coef_plot <- renderPlotly({
    d <- coefs() %>%
      filter(termino != "(Intercept)") %>%
      mutate(etiqueta = nombre_termino(termino))
    validate(need(nrow(d) > 0, "El modelo no tiene coeficientes distintos del intercepto."))
    d$etiqueta <- reorder(d$etiqueta, d$estimate)
    p <- ggplot(d, aes(estimate, etiqueta,
                       text = paste0(etiqueta, "<br>Estimación: ", round(estimate, 2),
                                     "<br>IC 95 %: ", round(low, 2), " a ", round(high, 2)))) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
      geom_pointrange(aes(xmin = low, xmax = high), colour = "#30638E") +
      labs(title = "Coeficientes e intervalos de confianza (años de esperanza de vida)",
           x = "Años por unidad de cada variable", y = NULL) +
      tema_gg
    ggplotly(p, tooltip = "text")
  })
  
  output$tab_metricas <- renderTable({
    m <- metricas_modelo(ajuste()$m)
    data.frame(Indicador = c("Observaciones", "R²", "R² ajustado", "RMSE (años)", "AIC"),
               Valor = c(format(m$n), sprintf("%.3f", m$R2), sprintf("%.3f", m$R2_aj),
                         sprintf("%.2f", m$RMSE), sprintf("%.1f", m$AIC)))
  })
  
  output$tab_efecto <- renderTable({
    a <- ajuste()
    req("log_pib" %in% a$t)
    e <- efecto_duplicar(a$m, a$d, a$t)
    e[[2]] <- sprintf("%+.2f", e[[2]])
    e
  })
  
  output$tab_coef <- renderDT({
    d <- coefs() %>%
      transmute(Término = nombre_termino(termino), Estimación = round(estimate, 3),
                `Error estándar` = round(se, 3), `IC 95 % inf.` = round(low, 3),
                `IC 95 % sup.` = round(high, 3), `Valor p` = signif(p, 3))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 15))
  })
  
  output$diag_res <- renderPlotly({
    a <- ajuste()
    d <- a$d
    d$ajustado <- fitted(a$m)
    d$residuo <- residuals(a$m)
    p <- ggplot(d, aes(ajustado, residuo, colour = continente,
                       text = paste0(country, " (", year, ")<br>Residuo: ", round(residuo, 1), " años"))) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_point(alpha = 0.6) +
      geom_smooth(data = d, mapping = aes(x = ajustado, y = residuo), method = "loess", formula = y ~ x,
                  se = FALSE, inherit.aes = FALSE, colour = "grey25", linewidth = 0.7) +
      scale_colour_manual(values = paleta_cont, name = NULL) +
      labs(title = "Residuos frente a valores ajustados", x = "Esperanza de vida ajustada", y = "Residuo (años)") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.25))
  })
  
  output$diag_qq <- renderPlotly({
    a <- ajuste()
    res <- residuals(a$m)
    
    # Calcular cuantiles explícitamente para evitar el error de plotly con stat_qq
    qq_datos <- as.data.frame(qqnorm(res, plot.it = FALSE))
    
    # Calcular pendiente e intercepto de la línea Q-Q teórica (cuartiles 25% y 75%)
    y_q <- quantile(res, probs = c(0.25, 0.75), na.rm = TRUE)
    x_q <- qnorm(c(0.25, 0.75))
    pendiente <- diff(y_q) / diff(x_q)
    intercepto <- y_q[1L] - pendiente * x_q[1L]
    
    p <- ggplot(qq_datos, aes(x = x, y = y,
                              text = paste0("Cuantil teórico: ", round(x, 2),
                                            "<br>Residuo: ", round(y, 2), " años"))) +
      geom_abline(slope = pendiente, intercept = intercepto, colour = "grey25") +
      geom_point(colour = "#30638E", alpha = 0.6) +
      labs(title = "Evaluación de normalidad de los residuos (Q-Q)",
           x = "Cuantiles teóricos",
           y = "Cuantiles de los residuos") +
      tema_gg
    
    ggplotly(p, tooltip = "text")
  })
  
  output$tab_comp <- renderDT({
    a <- ajuste()
    d <- comparar_modelos(a$d, es_panel()) %>%
      transmute(Modelo, Términos = Terminos, n, R2 = round(R2, 3), `R² ajustado` = round(R2_aj, 3),
                `RMSE (años)` = round(RMSE, 2), AIC = round(AIC, 1))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 6))
  })
  
  output$sim <- renderUI({
    req(is.numeric(input$sim_ingreso), !is.na(input$sim_ingreso), input$sim_ingreso > 0)
    nd <- tibble(log_pib = log10(input$sim_ingreso),
                 continente = factor(input$sim_cont, levels = levels(datos_base$continente)),
                 anio_c = input$sim_anio - 1952)
    p <- predict(modelo_ref, nd, interval = "prediction")
    interp(sprintf("Con un PIB per cápita de US$ %s en %s (%d), el modelo de referencia (ingreso + continente + tendencia; n = %d) estima %.1f años de esperanza de vida; intervalo de predicción al 95 %%: %.1f a %.1f. Es una estimación dentro del rango observado 1952–2007, no una proyección causal.",
                   formatC(round(input$sim_ingreso), big.mark = ",", format = "d"), input$sim_cont, input$sim_anio,
                   nobs(modelo_ref), p[1, "fit"], p[1, "lwr"], p[1, "upr"]))
  })
  
  # ------------------------------------------------------------------
  # 9 · Desigualdad de ingreso
  # ------------------------------------------------------------------
  desig_serie <- reactive({
    rango_valido()
    d <- datos_rango()
    validate(need(n_distinct(d$country) >= 5, "Se necesitan al menos 5 países para medir desigualdad."))
    desigualdad_serie(d, input$pct_ext / 100)
  })
  
  output$tarjetas_desig <- renderUI({
    d <- datos_corte()
    validate(need(nrow(d) >= 5, "Se necesitan al menos 5 países para medir desigualdad."))
    prop <- input$pct_ext / 100
    g_s <- gini_lorenz(d$gdpPercap)
    g_p <- gini_lorenz(d$gdpPercap, d$pop)
    r_s <- ratio_extremos_simple(d$gdpPercap, prop)
    r_p <- ratio_extremos_pond(d$gdpPercap, d$pop, prop)
    fluidRow(
      column(3, tarjeta(paste("Gini entre países,", input$corte), sprintf("%.2f", g_s),
                        "cada país cuenta igual (0 = igualdad, 1 = máxima desigualdad)")),
      column(3, tarjeta(paste("Gini entre personas,", input$corte), sprintf("%.2f", g_p),
                        "ponderado por población")),
      column(3, tarjeta("Brecha entre países", sprintf("%.1f veces", r_s),
                        sprintf("PIB per cápita del %d %% de países más ricos vs. el %d %% más pobre",
                                input$pct_ext, input$pct_ext))),
      column(3, tarjeta(paste0("PIB total (billones US$), ", input$corte), sprintf("%.1f", sum(d$pib_total) / 1e12),
                        sprintf("brecha entre personas (%d %% más rico vs. más pobre): %.1f veces", input$pct_ext, r_p)))
    )
  })
  
  output$pib_cont <- renderPlotly({
    rango_valido()
    d <- datos_rango() %>%
      group_by(year, continente) %>%
      summarise(pib = sum(pib_total), .groups = "drop") %>%
      group_by(year) %>%
      mutate(part = pib / sum(pib)) %>%
      ungroup()
    p <- ggplot(d, aes(year, part, fill = continente, group = continente,
                       text = paste0(continente, " · ", year, "<br>Participación: ", percent(part, accuracy = 0.1),
                                     "<br>PIB: US$ ", comma(round(pib / 1e9)), " mil millones"))) +
      geom_area(alpha = 0.9, colour = "white", linewidth = 0.2) +
      scale_fill_manual(values = paleta_cont, name = NULL) +
      scale_y_continuous(labels = percent) +
      labs(title = "Participación de cada continente\n en el PIB total de la muestra", x = NULL, y = "% del PIB total") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$gini_serie <- renderPlotly({
    l <- desig_serie() %>%
      select(year, gini_simple, gini_pond) %>%
      pivot_longer(-year, names_to = "tipo", values_to = "v") %>%
      mutate(tipo = ifelse(tipo == "gini_simple", lab_simple, lab_pond))
    p <- ggplot(l, aes(year, v, colour = tipo, group = tipo,
                       text = paste0(year, "<br>", tipo, "<br>Gini: ", sprintf("%.3f", v)))) +
      geom_line(linewidth = 1) + geom_point() +
      scale_colour_manual(values = col_tipo, name = NULL) +
      labs(title = "Coeficiente de Gini del PIB per cápita:\n ¿más o menos desigualdad?", x = NULL, y = "Gini") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$lorenz <- renderPlotly({
    anios <- sort(as.numeric(input$anios_lorenz))
    validate(need(length(anios) > 0, "Selecciona al menos un año para la curva de Lorenz."))
    d <- datos_cont() %>% filter(year %in% anios)
    validate(need(n_distinct(d$country) >= 5, "Se necesitan al menos 5 países para la curva de Lorenz."))
    curvas <- d %>%
      group_by(year) %>%
      group_modify(~ curva_lorenz(.x$gdpPercap, .x$pop) %>%
                     mutate(gini = gini_lorenz(.x$gdpPercap, .x$pop))) %>%
      ungroup() %>%
      mutate(serie = factor(sprintf("%d (Gini %.2f)", year, gini)))
    diagonal <- tibble(p = c(0, 1), L = c(0, 1))
    p <- ggplot(curvas, aes(p, L)) +
      geom_line(data = diagonal, colour = "grey60", linetype = "dashed") +
      geom_line(aes(colour = serie, group = serie,
                    text = paste0(year, "<br>El ", percent(p, accuracy = 1), " más pobre de la población<br>recibe el ",
                                  percent(L, accuracy = 0.1), " del PIB")), linewidth = 1) +
      scale_colour_viridis_d(end = 0.85, name = NULL) +
      scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
      labs(title = "Curva de Lorenz (ponderada por población)",
           x = "% acumulado de la población (de más pobre a más rica)", y = "% acumulado del PIB") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.25))
  })
  
  output$ratio_serie <- renderPlotly({
    l <- desig_serie() %>%
      select(year, ratio_simple, ratio_pond) %>%
      pivot_longer(-year, names_to = "tipo", values_to = "v") %>%
      mutate(tipo = ifelse(tipo == "ratio_simple", lab_simple, lab_pond))
    p <- ggplot(l, aes(year, v, colour = tipo, group = tipo,
                       text = paste0(year, "<br>", tipo, "<br>Brecha: ", sprintf("%.1f", v), " veces"))) +
      geom_line(linewidth = 1) + geom_point() +
      scale_colour_manual(values = col_tipo, name = NULL) +
      labs(title = sprintf("Brecha de ingreso: %d %% más rico\n vs. %d %% más pobre", input$pct_ext, input$pct_ext),
           x = NULL, y = "Veces") +
      tema_gg
    ggplotly(p, tooltip = "text") %>% layout(legend = list(orientation = "h", y = -0.2))
  })
  
  output$txt_desig <- renderUI({
    s <- desig_serie()
    validate(need(nrow(s) >= 2, "El rango de años debe abarcar al menos dos cortes distintos."))
    ini <- s[1, ]
    fin <- s[nrow(s), ]
    sentido <- function(a, b) if (b < a) "disminuyó" else "aumentó"
    cont <- datos_rango() %>%
      filter(year %in% c(ini$year, fin$year)) %>%
      group_by(year, continente) %>%
      summarise(pib = sum(pib_total), .groups = "drop") %>%
      group_by(year) %>%
      mutate(part = pib / sum(pib)) %>%
      ungroup() %>%
      select(-pib) %>%
      pivot_wider(names_from = year, values_from = part, names_prefix = "a") %>%
      mutate(cambio = .data[[paste0("a", fin$year)]] - .data[[paste0("a", ini$year)]])
    gana <- slice_max(cont, cambio, n = 1, with_ties = FALSE)
    interp(strong("Interpretación de la desigualdad. "),
           sprintf("Entre %d y %d el Gini entre países (cada país cuenta igual) %s de %.2f a %.2f, ",
                   ini$year, fin$year, sentido(ini$gini_simple, fin$gini_simple), ini$gini_simple, fin$gini_simple),
           sprintf("mientras que el Gini entre personas (ponderado por población) %s de %.2f a %.2f. ",
                   sentido(ini$gini_pond, fin$gini_pond), ini$gini_pond, fin$gini_pond),
           if (sentido(ini$gini_simple, fin$gini_simple) != sentido(ini$gini_pond, fin$gini_pond))
             "Las dos medidas se mueven en direcciones distintas: el país típico y la persona típica vivieron procesos diferentes, porque unos pocos países muy poblados (como China o India) pesan mucho en la medida ponderada. "
           else if (abs(fin$gini_pond - ini$gini_pond) > abs(fin$gini_simple - ini$gini_simple))
             "La medida ponderada cambia más que la simple, lo que indica que el movimiento se concentra en países muy poblados (como China o India). "
           else
             "La medida simple cambia más que la ponderada: el movimiento se concentra en países de menor población. ",
           if (nrow(cont) > 1 && gana$cambio > 0)
             sprintf("%s es el continente que más ganó participación en el PIB total (%+.1f puntos porcentuales). ",
                     gana$continente, 100 * gana$cambio),
           br(), em("Limitación: se asume que todos los habitantes de un país reciben su PIB per cápita promedio, ",
                    "por lo que estos indicadores miden la desigualdad entre países y no la desigualdad dentro de cada país."))
  })
  
  # ------------------------------------------------------------------
  # Datos y método
  # ------------------------------------------------------------------
  output$tab_dicc <- renderDT(datatable(diccionario, rownames = FALSE, options = list(dom = "t", pageLength = 15)))
  
  datos_tabla <- reactive({
    datos_rango() %>%
      transmute(País = country, Continente = continente, Año = year,
                `Esperanza de vida` = round(lifeExp, 1), Población = pop,
                `PIB per cápita` = round(gdpPercap, 0),
                `PIB total (mil millones US$)` = round(pib_total / 1e9, 1),
                `Brecha de Preston` = round(brecha_preston, 2), `Tramo de vida` = tramo_vida)
  })
  output$tab_datos <- renderDT(datatable(datos_tabla(), rownames = FALSE, filter = "top",
                                         options = list(pageLength = 10)))
  output$descarga <- downloadHandler(
    filename = function() paste0("gapminder_filtrado_", input$rango[1], "_", input$rango[2], ".csv"),
    content = function(file) write.csv(datos_tabla(), file, row.names = FALSE, fileEncoding = "UTF-8")
  )
}

shinyApp(ui = ui, server = server)

