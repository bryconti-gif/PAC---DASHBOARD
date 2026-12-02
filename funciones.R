# =====================================================================
# funciones.R
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(gapminder)
  library(scales)
})

# ---------------------------------------------------------------------
# 1. Constantes de presentación
# ---------------------------------------------------------------------
continentes_es <- c(Africa = "África", Americas = "América", Asia = "Asia",
                    Europe = "Europa", Oceania = "Oceanía")

paleta_cont <- c("África" = "#D1495B", "América" = "#00A6A6", "Asia" = "#EDAE49",
                 "Europa" = "#30638E", "Oceanía" = "#6BA368")

etiquetas_tramo <- c("< 50 años", "50 a 59 años", "60 a 69 años", "≥ 70 años")
colores_tramo   <- setNames(c("#B2182B", "#EF8A62", "#67A9CF", "#2166AC"), etiquetas_tramo)

lab_simple <- "Simple (cada país cuenta igual)"
lab_pond   <- "Ponderada por población"
col_tipo   <- setNames(c("#7A7A7A", "#30638E"), c(lab_simple, lab_pond))

etiquetas_term <- c(log_pib = "log10 PIB per cápita", continente = "continente",
                    anio_c = "año (desde 1952)", log_pop = "log10 población",
                    "log_pib:continente" = "ingreso × continente")

# ---------------------------------------------------------------------
# 2. Base analítica
#    Unidad: país-año (142 países × 12 cortes = 1 704 filas).
#    Derivadas: log_pib, log_pop (logaritmos decimales); anio_c (años
#    desde 1952); tramo_vida; esperada_preston y brecha_preston.
# ---------------------------------------------------------------------
codigos <- country_codes %>%
  mutate(country = as.character(country)) %>%
  select(country, iso_alpha)

datos_base <- gapminder %>%
  mutate(country = as.character(country),
         continente = factor(unname(continentes_es[as.character(continent)]),
                             levels = unname(continentes_es)),
         log_pib = log10(gdpPercap),
         log_pop = log10(pop),
         anio_c = year - 1952,
         pib_total = gdpPercap * pop,
         tramo_vida = cut(lifeExp, breaks = c(0, 50, 60, 70, Inf),
                          labels = etiquetas_tramo, right = FALSE)) %>%
  select(-continent) %>%
  left_join(codigos, by = "country") %>%
  group_by(year) %>%
  mutate(esperada_preston = fitted(lm(lifeExp ~ log_pib)),
         brecha_preston = lifeExp - esperada_preston) %>%
  ungroup()

# ---------------------------------------------------------------------
# 3. Utilidades
# ---------------------------------------------------------------------
fmt_pob <- function(x) paste0(format(round(x / 1e6), big.mark = ","), " millones")

desv_pond <- function(x, w) {
  m <- weighted.mean(x, w)
  sqrt(weighted.mean((x - m)^2, w))
}

# ---------------------------------------------------------------------
# 4. Ponderación: media simple (denominador = nº de países) frente a
#    media ponderada (denominador = población total de la muestra).
# ---------------------------------------------------------------------
resumen_ponderado <- function(df) {
  df %>%
    group_by(year) %>%
    summarise(n_paises = n(),
              poblacion = sum(pop),
              media_simple = mean(lifeExp),
              media_pond = weighted.mean(lifeExp, pop),
              sd_simple = sd(lifeExp),
              sd_pond = desv_pond(lifeExp, pop),
              .groups = "drop")
}

# ---------------------------------------------------------------------
# 5. Descomposición del cambio en esperanza de vida
#    Δ = pendiente de Preston (año inicial) × Δlog10(PIB) + resto.
#    "Efecto ingreso" = avance si el país se hubiese movido solo a lo
#    largo de la curva del año inicial.
#    "Otros factores" = desplazamiento vertical de la curva.
#    Descomposición descriptiva, no causal.
# ---------------------------------------------------------------------
descomponer <- function(anio_ini, anio_fin) {
  ini <- datos_base %>% filter(year == anio_ini)
  fin <- datos_base %>% filter(year == anio_fin)
  b <- coef(lm(lifeExp ~ log_pib, data = ini))[["log_pib"]]
  ini <- ini %>% select(country, continente, iso_alpha,
                        le_ini = lifeExp, x_ini = log_pib, pop_ini = pop)
  fin <- fin %>% select(country, le_fin = lifeExp, x_fin = log_pib, pop_fin = pop)
  inner_join(ini, fin, by = "country") %>%
    mutate(b_base = b,
           delta_vida = le_fin - le_ini,
           efecto_ingreso = b * (x_fin - x_ini),
           efecto_otros = delta_vida - efecto_ingreso,
           multiplicador_pib = 10^(x_fin - x_ini))
}

# ---------------------------------------------------------------------
# 6. Retrocesos: caídas entre cortes consecutivos.
# ---------------------------------------------------------------------
caidas_base <- datos_base %>%
  arrange(country, year) %>%
  group_by(country) %>%
  mutate(anio_ini = lag(year),
         le_ini = lag(lifeExp),
         cambio = lifeExp - le_ini) %>%
  ungroup() %>%
  filter(!is.na(cambio), cambio < 0) %>%
  mutate(periodo = paste0(anio_ini, "–", year))

# ---------------------------------------------------------------------
# 7. Modelamiento
# ---------------------------------------------------------------------
terminos_modelo <- function(sel, datos, panel) {
  t <- character()
  if ("log_pib" %in% sel) t <- c(t, "log_pib")
  if ("continente" %in% sel && nlevels(droplevels(datos$continente)) > 1) t <- c(t, "continente")
  if ("anio" %in% sel && panel && length(unique(datos$year)) > 1) t <- c(t, "anio_c")
  if ("log_pop" %in% sel) t <- c(t, "log_pop")
  if ("interaccion" %in% sel && all(c("log_pib", "continente") %in% t)) t <- c(t, "log_pib:continente")
  t
}

ajustar_modelo <- function(datos, terminos) {
  datos <- droplevels(datos)
  lm(reformulate(terminos, response = "lifeExp"), data = datos)
}

# Coeficientes con IC 95 %. En panel se usa la matriz de varianzas
# agrupada por país (sandwich::vcovCL) con t de G − 1 grados de libertad.
tabla_coef <- function(m, datos, robusto = FALSE) {
  b <- coef(m)
  if (robusto) {
    V <- sandwich::vcovCL(m, cluster = datos$country, type = "HC1")
    gl <- length(unique(datos$country)) - 1
  } else {
    V <- vcov(m)
    gl <- df.residual(m)
  }
  se <- sqrt(diag(V))
  est <- unname(b)
  se <- unname(se)
  tt <- est / se
  q <- qt(0.975, gl)
  tibble(termino = names(b), estimate = est, se = se,
         low = est - q * se, high = est + q * se,
         p = 2 * pt(-abs(tt), gl))
}

metricas_modelo <- function(m) {
  s <- summary(m)
  tibble(n = nobs(m), R2 = s$r.squared, R2_aj = s$adj.r.squared,
         RMSE = sqrt(mean(residuals(m)^2)), AIC = AIC(m))
}

nombre_termino <- function(x) {
  x <- sub("^\\(Intercept\\)$", "Intercepto", x)
  x <- sub("^log_pib:continente(.*)$", "Ingreso × \\1", x)
  x <- sub("^continente(.*)$", "Continente: \\1", x)
  x <- sub("^log_pib$", "log10 PIB per cápita", x)
  x <- sub("^anio_c$", "Año (desde 1952)", x)
  x <- sub("^log_pop$", "log10 población", x)
  x
}

especificaciones <- list(
  "M1: ingreso"                            = c("log_pib"),
  "M2: + continente"                       = c("log_pib", "continente"),
  "M3: + tendencia temporal"               = c("log_pib", "continente", "anio"),
  "M4: + población"                        = c("log_pib", "continente", "anio", "log_pop"),
  "M5: + interacción ingreso × continente" = c("log_pib", "continente", "anio", "log_pop", "interaccion")
)

comparar_modelos <- function(datos, panel) {
  datos <- droplevels(datos)
  filas <- lapply(names(especificaciones), function(nm) {
    t <- terminos_modelo(especificaciones[[nm]], datos, panel)
    if (!length(t)) return(NULL)
    metricas_modelo(ajustar_modelo(datos, t)) %>%
      mutate(Modelo = nm, Terminos = paste(t, collapse = " + "), .before = 1)
  })
  bind_rows(filas)
}

# Años de esperanza de vida asociados a duplicar el PIB per cápita
efecto_duplicar <- function(m, datos, terminos) {
  con_inter <- "log_pib:continente" %in% terminos
  niveles <- levels(datos$continente)
  grupos <- if (con_inter) niveles else niveles[1]
  nd <- tibble(continente = factor(grupos, levels = niveles),
               anio_c = mean(datos$anio_c), log_pop = mean(datos$log_pop))
  p0 <- predict(m, newdata = mutate(nd, log_pib = 3))
  p1 <- predict(m, newdata = mutate(nd, log_pib = 3 + log10(2)))
  tibble(Grupo = if (con_inter) grupos else "Todos los países",
         `Años asociados a duplicar el ingreso` = unname(p1 - p0))
}

# Modelo de referencia del simulador (ingreso + continente + tendencia)
modelo_ref <- lm(lifeExp ~ log_pib + continente + anio_c, data = datos_base)

# ---------------------------------------------------------------------
# 8. Desigualdad de ingreso entre países
#    Supuesto: cada habitante recibe el PIB per cápita de su país, por lo
#    que se mide la desigualdad ENTRE países, no dentro de ellos.
#    Simple: cada país pesa 1. Ponderada: cada país pesa su población.
# ---------------------------------------------------------------------
curva_lorenz <- function(x, w = rep(1, length(x))) {
  o <- order(x)
  x <- as.numeric(x[o])
  w <- as.numeric(w[o])  # pop es entero: evita desbordamiento en cumsum
  tibble(p = c(0, cumsum(w) / sum(w)),
         L = c(0, cumsum(x * w) / sum(x * w)))
}

# Gini = 1 − 2 × área bajo la curva de Lorenz (regla del trapecio)
gini_lorenz <- function(x, w = rep(1, length(x))) {
  l <- curva_lorenz(x, w)
  1 - sum(diff(l$p) * (head(l$L, -1) + tail(l$L, -1)))
}

# PIB per cápita medio del prop % de países más ricos / más pobres
ratio_extremos_simple <- function(x, prop) {
  k <- max(1, floor(length(x) * prop))
  s <- sort(x)
  mean(tail(s, k)) / mean(head(s, k))
}

# Ingreso medio del prop % de personas más ricas / más pobres
ratio_extremos_pond <- function(x, w, prop) {
  l <- curva_lorenz(x, w)
  abajo  <- approx(l$p, l$L, xout = prop, ties = mean)$y
  arriba <- 1 - approx(l$p, l$L, xout = 1 - prop, ties = mean)$y
  arriba / abajo
}

desigualdad_serie <- function(df, prop = 0.10) {
  df %>%
    group_by(year) %>%
    summarise(n_paises = n(),
              gini_simple = gini_lorenz(gdpPercap),
              gini_pond = gini_lorenz(gdpPercap, pop),
              ratio_simple = ratio_extremos_simple(gdpPercap, prop),
              ratio_pond = ratio_extremos_pond(gdpPercap, pop, prop),
              pib_total = sum(pib_total),
              .groups = "drop")
}

# ---------------------------------------------------------------------
# 9. Diccionario de datos
# ---------------------------------------------------------------------
diccionario <- tibble::tribble(
  ~Variable, ~Descripción, ~Unidad,
  "country", "País", "Texto (142 países)",
  "continente", "Continente traducido de gapminder::continent", "Categoría (5)",
  "year", "Año de observación (cortes cada cinco años)", "Año (1952–2007)",
  "lifeExp", "Esperanza de vida al nacer", "Años",
  "pop", "Población total", "Habitantes",
  "gdpPercap", "PIB per cápita (PPA, dólares internacionales)", "US$ por persona",
  "log_pib", "Log10 del PIB per cápita (derivada)", "log10(US$)",
  "log_pop", "Log10 de la población (derivada)", "log10(hab.)",
  "anio_c", "Años transcurridos desde 1952 (derivada)", "Años",
  "pib_total", "PIB total del país = gdpPercap × pop (derivada)", "US$ (PPA)",
  "tramo_vida", "Tramo de esperanza de vida: <50, 50–59, 60–69, ≥70 (derivada)", "Categoría (4)",
  "esperada_preston", "Esperanza de vida predicha por la curva ingreso–longevidad del mismo año (derivada)", "Años",
  "brecha_preston", "lifeExp − esperada_preston; positivo = vive más de lo que su ingreso predice (derivada)", "Años",
  "iso_alpha", "Código ISO-3 del país para el mapa (gapminder::country_codes)", "Texto (3 letras)"
)

