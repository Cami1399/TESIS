
# 1. LIBRERIAS Y PARAMETROS -----

## 1.1 Librerias ----
library(tidyverse)   # dplyr, tidyr, ggplot2, stringr, purrr, etc.
library(readxl)      # lectura del Excel (no viene dentro de tidyverse)

## 1.2 Paleta y letra de la tesis ----
# Paleta "excel_Violet" del paquete ggthemes, por medio de paletteer: R reparte los colores con scale_fill_paletteer_d() y scale_colour_paletteer_d().
# Los puntos toman el color de su caja.
# En los graficos de lineas se usa la paleta "winter_bright" del paquete ggprism (por medio de paletteer), de tonos azules y morados con mas contraste, para que las lineas se distingan.
# Fondo blanco y letra serif en todos los graficos; las lineas de referencia van en gris.
color_ref <- "grey30"
# Color del texto sobre cada barra (blanco o negro), segun lo oscuro del tono que R asigna con PuBu
texto_contraste <- function(n) {
  colores <- as.character(paletteer::paletteer_d("ggthemes::excel_Violet"))[seq_len(n)]
  ifelse(colSums(grDevices::col2rgb(colores) * c(.299, .587, .114)) / 255 < .55, "white", "black")
}
update_geom_defaults("text", list(family = "serif"))

## 1.3 Parametros que puedes cambiar ----
carpeta_excel <- "C:/Users/camil/OneDrive/Desktop/TESIS/DATAS_PROCESADAS"
ruta_excel    <- file.path(carpeta_excel, "05_FAY_HERRIOT", "comparacion_original_gvf_fay_herriot.xlsx")

# Los graficos y las tablas como imagen van a SCRIPTS/SALIDAS_EXPLORACIONES/salidas_visualizacion.
if (!exists("carpeta_imagenes")) carpeta_imagenes <- "C:/Users/camil/OneDrive/Desktop/TESIS/SCRIPTS/SALIDAS_EXPLORACIONES"
carpeta_graficos <- file.path(carpeta_imagenes, "salidas_visualizacion")
carpeta_tablas   <- carpeta_graficos
marca_muestra    <- 60      # marca INEC de tamano de muestra

dir.create(carpeta_graficos, showWarnings = FALSE, recursive = TRUE)
dir.create(carpeta_tablas, showWarnings = FALSE, recursive = TRUE)

## 1.4 Funcion auxiliar para guardar graficos ----
# Todos los textos de los graficos en negro (titulos, ejes, leyendas, recuadros y notas).
# Solo cambia los textos que el grafico muestra; los que estan ocultos (element_blank) se quedan ocultos.
textos_tema <- c("text", "plot.title", "plot.subtitle", "plot.caption", "axis.title", "axis.title.x", "axis.title.y",
                 "axis.text", "axis.text.x", "axis.text.y", "axis.text.x.top", "legend.text", "legend.title", "strip.text")
texto_negro <- function(g) {
  tema <- ggplot2::complete_theme(g$theme)
  visibles <- Filter(\(e) !inherits(ggplot2::calc_element(e, tema), "element_blank"), textos_tema)
  g + do.call(theme, setNames(rep(list(element_text(colour = "black")), length(visibles)), visibles))
}
guardar_png <- function(g, nombre, ancho, alto, dpi = 130, carpeta = carpeta_graficos) {
  ggsave(file.path(carpeta, nombre), texto_negro(g), width = ancho, height = alto, dpi = dpi)
}




# 2. LECTURA Y PREPARACION DE LOS DATOS -----
## 2.1 Lectura del Excel ----
stopifnot(file.exists(ruta_excel))
# Archivo de ESTIMACION_AREAS_PEQUENAS_MODELO_FH.R.
est <- read_excel(ruta_excel, sheet = "Comparacion")

columnas_necesarias <- c("anio", "provincia", "canton", "indicador",
                         "muestra_denominador", "theta_dir_pct",
                         "ee_dir_pp", "ic_inf_dir_pct",
                         "ic_sup_dir_pct", "error_maximo_tolerable_pp",
                         "ee_gvf_pp", "theta_fh_pct",
                         "rmse_fh_pp", "gamma_d")
stopifnot(all(columnas_necesarias %in% names(est)))

## 2.2 Etiquetas de indicadores y preparacion ----
etiquetas_indicador <- c(
  inasistencia_12_17                        = "Inasistencia 12-17",
  desempleo_general                         = "Desempleo",
  pobreza_ingresos                          = "Pobreza por ingresos",
  nbi_adolescentes_12_17  = "NBI adolescente (12 a 17 años)",
  monoparental_jefatura_aproximacion        = "Monoparentalidad (proxy)")
indicadores <- intersect(names(etiquetas_indicador), unique(est$indicador))

est <- est %>%
  filter(indicador %in% indicadores) %>%
  mutate(
    provincia = ifelse(str_detect(provincia, "Santo Domingo"), "Santo Domingo", provincia),
    etiqueta  = unname(etiquetas_indicador[indicador]))

## 2.3 Resumen de lo leido ----
print(est %>%
        group_by(Indicador = etiqueta) %>%
        summarise(`Celdas con valor` = sum(!is.na(theta_dir_pct)),
                  `Sin dato (muestra 0)` = sum(is.na(theta_dir_pct) | muestra_denominador == 0, na.rm = TRUE),
                  `Error original cero` = sum(ee_dir_pp <= 1e-10, na.rm = TRUE),
                  `Muestra < 60`     = sum(muestra_denominador > 0 & muestra_denominador < marca_muestra,
                                           na.rm = TRUE),
                  .groups = "drop"))


# -----------------------------------------------------------------------------#
# 3. OBJETOS Y TABLAS DE MUESTRA BAJA (MENOR A 60) -----
## Base cantonal de muestra baja (menor a 60) ----
# Un renglon por canton-anio-indicador con muestra entre 1 y 59.
# Los canton-anios con muestra cero no tienen dato y no se incluyen.
base_muestra_baja <- est %>%
  filter(!is.na(muestra_denominador),
         muestra_denominador > 0,
         muestra_denominador < marca_muestra) %>%
  mutate(
    cv_gvf_pct       = ifelse(theta_dir_pct > 0,
                              ee_gvf_pp / theta_dir_pct * 100, NA_real_),
    cv_fh_pct = ifelse(theta_fh_pct > 0,
                              rmse_fh_pp / theta_fh_pct * 100, NA_real_)) %>%
  arrange(etiqueta, provincia, canton, anio)


## Objeto 1: lista de canton-anio-indicador con muestra menor a 60 ----
lista_muestra_baja <- base_muestra_baja %>%
  transmute(Indicador = etiqueta,
            Provincia = provincia,
            Canton    = canton,
            Anio      = anio,
            Muestra   = muestra_denominador)

print(lista_muestra_baja, n = Inf, width = Inf)


## Objeto 2: errores y CV en cada etapa (original, GVF, suavizado) ----
# Error estandar y CV: original (antes), con GVF (varianza suavizada) y suavizado final (despues de la estimacion en areas pequenas).
# El modelo usa la varianza suavizada (GVF) en todos los canton-anio.
errores_muestra_baja <- base_muestra_baja %>%
  transmute(Indicador = etiqueta,
            Provincia = provincia,
            Canton    = canton,
            Anio      = anio,
            Muestra   = muestra_denominador,
            `Error estándar original (pp)`   = round(ee_dir_pp, 2),
            `CV original (%)`                = round(cv_dir_pct, 1),
            `Error estándar con GVF (pp)`    = round(ee_gvf_pp, 2),
            `CV con GVF (%)`                 = round(cv_gvf_pct, 1),
            `Error estándar suavizado (pp)`  = round(rmse_fh_pp, 2),
            `CV suavizado (%)`               = round(cv_fh_pct, 1))

print(errores_muestra_baja, n = Inf, width = Inf)


## Objeto 3: estimacion original vs estimacion suavizada ----
# Valor del indicador (%) antes y despues de la estimacion en areas pequenas.
estimaciones_muestra_baja <- base_muestra_baja %>%
  transmute(Indicador = etiqueta,
            Provincia = provincia,
            Canton    = canton,
            Anio      = anio,
            Muestra   = muestra_denominador,
            `Estimación original (%)`  = round(theta_dir_pct, 2),
            `Estimación suavizada (%)` = round(theta_fh_pct, 2),
            `Cambio (pp)`              = round(theta_fh_pct - theta_dir_pct, 2))

print(estimaciones_muestra_baja, n = Inf, width = Inf)


# ------------------------------------------------------------------------------ #
# VISUALIZACION. CV SEGUN EL TAMANO DE MUESTRA: 6 IMAGENES -----

# Tres tipos de CV, cada uno con dos imagenes:
#   GENERAL : los 5 anios juntos.
#   PANEL   : un cuadro por anio (2021 a 2025), en una fila horizontal.
# Tipos de CV:
#   CV original  = error estandar directo / valor original * 100
#   CV con GVF   = error estandar con varianza suavizada por GVF / valor original * 100 (antes de la estimacion en areas pequenas)
#   CV suavizado = error estandar final (Fay-Herriot) / valor suavizado * 100 (despues de la estimacion en areas pequenas)
# Misma escala vertical en las 6 imagenes.

## Anios, etiquetas y paleta ----
anios_referencia <- sort(unique(est$anio))

etiquetas_g7 <- c(
  inasistencia_12_17                       = "Inasistencia escolar (12–17)",
  desempleo_general                        = "Desempleo general",
  nbi_adolescentes_12_17 = "NBI adolescente (12 a 17 años)",
  monoparental_jefatura_aproximacion       = "Monoparentalidad (aproximación)",
  pobreza_ingresos                         = "Pobreza por ingresos")
orden_g7 <- intersect(names(etiquetas_g7), indicadores)

## Datos ----
d8 <- est %>%
  filter(anio %in% anios_referencia, indicador %in% orden_g7,
         !is.na(theta_dir_pct), muestra_denominador > 0) %>%
  mutate(ind7   = factor(unname(etiquetas_g7[indicador]), levels = unname(etiquetas_g7[orden_g7])),
         rango_muestra = factor(ifelse(muestra_denominador >= marca_muestra, "60 o más", "Menos de 60"),
                                levels = c("Menos de 60", "60 o más")),
         error_cero = ee_dir_pp <= 1e-10,
         cv_pct_sin_error_cero = ifelse(error_cero, NA_real_, cv_dir_pct),
         cv_gvf_pct       = ifelse(theta_dir_pct > 0, ee_gvf_pp / theta_dir_pct * 100, NA_real_),
         cv_fh_pct = ifelse(theta_fh_pct > 0, rmse_fh_pp / theta_fh_pct * 100, NA_real_))

limite_orig <- max(d8$cv_pct_sin_error_cero, d8$cv_fh_pct, na.rm = TRUE)   # misma escala en las 6 imagenes
n_fuera_gvf <- sum(d8$cv_gvf_pct > limite_orig, na.rm = TRUE)

## Funcion del grafico ----
# solo_general = TRUE : un grafico con los 5 anios juntos.
# solo_general = FALSE: panel horizontal, un cuadro por anio en una fila.
grafico_cv_muestra <- function(datos, columna, titulo, eje_y, nota, limite, solo_general = FALSE) {
  datos <- datos %>% mutate(cv = .data[[columna]]) %>% filter(!is.na(cv))
  if (solo_general) {
    datos <- datos %>% mutate(panel = factor("Los 5 años"))
  } else {datos <- datos %>% mutate(panel = factor(as.character(anio), levels = as.character(anios_referencia)))}
  ggplot(datos, aes(rango_muestra, cv, fill = ind7)) +
    geom_point(aes(colour = ind7), position = position_jitterdodge(jitter.width = .15, dodge.width = .8),
               size = ifelse(solo_general, 1, 0.8), alpha = .6, show.legend = FALSE) +
    geom_boxplot(position = position_dodge(.8), width = .7, linewidth = .4, outlier.shape = NA) +
    {if (!solo_general) facet_wrap(~panel, nrow = 1)} +
    paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet", name = NULL) +
    paletteer::scale_colour_paletteer_d("ggthemes::excel_Violet", guide = "none") +
    scale_y_continuous(labels = function(x) paste0(x, "%"), breaks = seq(0, 400, 20),
                       expand = expansion(mult = c(0, .05))) +
    coord_cartesian(ylim = c(0, limite)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(title = titulo, x = "Tamaño de la muestra (registros)", y = eje_y, caption = nota) +
    theme_minimal(base_size = 13, base_family = "serif") +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "grey92"),
          axis.line = element_line(colour = "grey20"),
          strip.text = element_text(face = "bold", size = 13),
          plot.title = element_text(family = "serif", face = "bold", size = 21),
          plot.title.position = "plot",
          plot.caption = element_text(hjust = 0, size = 9.5, lineheight = 1.4, colour = "black"),
          plot.caption.position = "plot",
          plot.margin = margin(15, 25, 10, 25), legend.position = "bottom")
}

## Notas al pie ----
nota_c <- paste0(
  "Cada punto es un cantón-año. CV original = error original ÷ dato original × 100. La línea de la caja es la mediana.\n",
  "No se dibujan los cantón-año sin dato, con dato de 0 % o con error original de cero.")

nota_g <- paste0(
  "Cada punto es un cantón-año. CV con GVF = error con la varianza GVF ÷ dato original × 100. La línea de la caja es la mediana.\n",
  "La escala se recorta en ", round(limite_orig), " %; ", n_fuera_gvf, " cantón-año quedan fuera del dibujo, pero cuentan en las cajas.\n",
  "No se dibujan los cantón-año sin dato o con dato de 0 %.")

nota_d <- paste0(
  "Cada punto es un cantón-año. CV Fay-Herriot = error Fay-Herriot ÷ estimación Fay-Herriot × 100. La línea de la caja es la mediana.\n",
  "Solo cantón-año con muestra, agrupados por el tamaño de su muestra.")


# ==============================================================================
# CV ORIGINAL: general y panel por anio -----
# ==============================================================================
g1 <- grafico_cv_muestra(d8, "cv_pct_sin_error_cero",
                         "CV original según el tamaño de muestra, por indicador",
                         "Coeficiente de variación original (CV %)", nota_c, limite_orig, solo_general = TRUE)
guardar_png(g1, "1_cv_original_general.png", 11, 6.2, dpi = 200)

g2 <- grafico_cv_muestra(d8, "cv_pct_sin_error_cero",
                         "CV original según el tamaño de muestra, por indicador y año",
                         "Coeficiente de variación original (CV %)", nota_c, limite_orig)
guardar_png(g2, "2_cv_original_panel_anios.png", 26, 9, dpi = 200)


# CV CON GVF (antes de areas pequenas): general y panel por anio -----

g3 <- grafico_cv_muestra(d8, "cv_gvf_pct",
                         "CV con varianza suavizada (GVF) según el tamaño de muestra",
                         "Coeficiente de variación con GVF (CV %)", nota_g, limite_orig, solo_general = TRUE)
guardar_png(g3, "3_cv_gvf_general.png", 11, 6.2, dpi = 200)

g4 <- grafico_cv_muestra(d8, "cv_gvf_pct",
                         "CV con varianza suavizada (GVF) según el tamaño de muestra, por año",
                         "Coeficiente de variación con GVF (CV %)", nota_g, limite_orig)
guardar_png(g4, "4_cv_gvf_panel_anios.png", 26, 9, dpi = 200)


# CV SUAVIZADO (despues de areas pequenas): general y panel por anio -----

g5 <- grafico_cv_muestra(d8, "cv_fh_pct",
                         "CV Fay-Herriot según el tamaño de muestra, por indicador",
                         "Coeficiente de variación Fay-Herriot (CV %)", nota_d, limite_orig, solo_general = TRUE)
guardar_png(g5, "5_cv_suavizado_general.png", 11, 6.2, dpi = 200)

g6 <- grafico_cv_muestra(d8, "cv_fh_pct",
                         "CV Fay-Herriot según el tamaño de muestra, por indicador y año",
                         "Coeficiente de variación Fay-Herriot (CV %)", nota_d, limite_orig)
guardar_png(g6, "6_cv_suavizado_panel_anios.png", 26, 9, dpi = 200)



# BASE DE SALTOS ENTRE ANIOS (la usan los ejemplos de abajo) -----


# Funcion auxiliar: maximo que devuelve NA si todo es NA (en vez de -Inf con aviso)
max_seguro <- function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)

base_saltos <- est %>%
  arrange(provincia, canton, indicador, anio) %>%
  group_by(provincia, canton, indicador) %>%
  mutate(salto_original  = abs(theta_dir_pct  - lag(theta_dir_pct)),
         salto_suavizado = abs(theta_fh_pct - lag(theta_fh_pct)),
         sin_dato   = is.na(theta_dir_pct),
         error_cero = !is.na(ee_dir_pp) & ee_dir_pp <= 1e-10) %>%
  ungroup()



# EJEMPLO 1: EL CANTON CON LOS SALTOS MAS ABRUPTOS -----

# 1) Ranking de cantones por saltos entre anios consecutivos (solo cantones con los 25 datos).
ranking_saltos <- base_saltos %>%
  group_by(provincia, canton, indicador) %>%
  summarise(anios = n(),
            max_salto_original  = suppressWarnings(max(salto_original,  na.rm = TRUE)),
            max_salto_suavizado = suppressWarnings(max(salto_suavizado, na.rm = TRUE)),
            .groups = "drop") %>%
  filter(anios == 5) %>%
  group_by(provincia, canton) %>%
  filter(n() == 5) %>%
  summarise(`Suma de saltos máximos original (pp)`  = round(sum(max_salto_original), 1),
            `Suma de saltos máximos suavizado (pp)` = round(sum(max_salto_suavizado), 1),
            .groups = "drop") %>%
  arrange(desc(`Suma de saltos máximos original (pp)`))
print(ranking_saltos, n = 15, width = Inf)

# 2) Canton elegido: el primero del ranking.
# Para fijar otro, escribe su nombre y su provincia en lugar de la seleccion automatica.
canton_saltos    <- ranking_saltos$canton[1]
provincia_saltos <- ranking_saltos$provincia[1]
print(paste("Ejemplo 1:", canton_saltos, "-", provincia_saltos))

# 3) Tabla: valores, saltos y muestra de los 5 indicadores en los 5 anios
tabla_saltos_canton <- base_saltos %>%
  filter(canton == canton_saltos, provincia == provincia_saltos) %>%
  transmute(Indicador = etiqueta, Anio = anio, Muestra = muestra_denominador,
            `Estimación original (%)`  = round(theta_dir_pct, 2),
            `Salto original (pp)`      = round(salto_original, 2),
            `Estimación suavizada (%)` = round(theta_fh_pct, 2),
            `Salto suavizado (pp)`     = round(salto_suavizado, 2)) %>%
  arrange(Indicador, Anio)
print(tabla_saltos_canton, n = Inf, width = Inf)

# 4) Datos del grafico en formato largo
datos_saltos_largo <- base_saltos %>%
  filter(canton == canton_saltos, provincia == provincia_saltos) %>%
  select(etiqueta, anio, muestra_denominador,
         Original = theta_dir_pct, `Fay-Herriot` = theta_fh_pct) %>%
  pivot_longer(c(Original, `Fay-Herriot`), names_to = "etapa", values_to = "valor") %>%
  mutate(etapa = factor(etapa, levels = c("Original", "Fay-Herriot")))

# Misma escala vertical en cada indicador, en todas las imagenes
limites_saltos <- datos_saltos_largo %>%
  group_by(etiqueta) %>%
  summarise(lo = 0, hi = max(valor, na.rm = TRUE) * 1.15, .groups = "drop") %>%
  pivot_longer(c(lo, hi), values_to = "y") %>%
  mutate(anio = min(datos_saltos_largo$anio))

# 5) Funcion del grafico: un panel por indicador, los anios en el eje X
grafico_saltos <- function(etapas, titulo) {
  d <- filter(datos_saltos_largo, etapa %in% etapas)
  ggplot(d, aes(anio, valor, colour = etapa, group = etapa)) +
    geom_blank(data = limites_saltos, aes(x = anio, y = y), inherit.aes = FALSE) +
    geom_line(linewidth = .9) +
    geom_point(size = 2.6) +
    geom_text(data = filter(d, etapa == etapas[1]),
              aes(label = paste0("n=", muestra_denominador)),
              vjust = -1, size = 3.4, colour = "black", show.legend = FALSE) +
    facet_wrap(~ etiqueta, nrow = 2, scales = "free_y") +
    paletteer::scale_colour_paletteer_d("ggprism::winter_bright", name = NULL) +
    scale_x_continuous(breaks = 2021:2025, expand = expansion(mult = 0.13)) +
    scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, .05))) +
    labs(title = titulo, x = "Año", y = "Estimación del indicador (%)",
         caption = paste0("n = registros encuestados del indicador en el cantón y el año. ",
                          "Cada recuadro tiene su propia escala.")) +
    theme_minimal(base_size = 12, base_family = "serif") +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold", size = 10.5),
          plot.title = element_text(family = "serif", face = "bold", size = 17),
          plot.title.position = "plot",
          plot.caption = element_text(hjust = 0, size = 9, colour = "black"),
          plot.caption.position = "plot", legend.position = "bottom")
}

nombre_cantones <- paste0(canton_saltos, " (", provincia_saltos, ")")
g_saltos_pc_ambos <- grafico_saltos(c("Original", "Fay-Herriot"),
                                    paste0("Dato original y Fay-Herriot: ", nombre_cantones))

print(g_saltos_pc_ambos)
guardar_png(g_saltos_pc_ambos, "ejemplo_1_saltos_ambos.png", 11, 7, dpi = 200)



# EJEMPLO 2: SALTOS ABRUPTOS SIN CEROS NO ESTIMABLES -----


## Parametros de esta seccion (cambialos si quieres) ----
max_error_cero  <- 0    # maximo de cantón-indicador-año con error original cero que se tolera
min_muestra_req <- 30   # muestra minima (en todos los indicadores y años) para entrar al ranking


## 2) Diagnostico de calidad por canton ----
diagnostico_cantones <- base_saltos %>%
  group_by(provincia, canton) %>%
  summarise(datos_validos     = sum(!sin_dato),
            con_NA            = sum(sin_dato),
            errores_cero      = sum(error_cero),
            ceros_exactos     = sum(theta_dir_pct == 0, na.rm = TRUE),
            muestra_minima    = suppressWarnings(min(muestra_denominador, na.rm = TRUE)),
            .groups = "drop")


## 3) Ranking de cantones por saltos (solo cantones confiables) ----
saltos_por_indicador <- base_saltos %>%
  group_by(provincia, canton, indicador) %>%
  summarise(max_salto_original  = max_seguro(salto_original),
            max_salto_suavizado = max_seguro(salto_suavizado),
            .groups = "drop")

ranking_saltos <- saltos_por_indicador %>%
  group_by(provincia, canton) %>%
  summarise(suma_original  = sum(max_salto_original,  na.rm = TRUE),
            suma_suavizado = sum(max_salto_suavizado, na.rm = TRUE),
            .groups = "drop") %>%
  inner_join(diagnostico_cantones, by = c("provincia", "canton")) %>%
  filter(datos_validos == 25,                 # sin NA: los 5 indicadores x 5 anios
         errores_cero <= max_error_cero,      # sin ceros no estimables
         muestra_minima >= min_muestra_req) %>%
  transmute(Provincia = provincia,
            Canton    = canton,
            `Suma de saltos máximos original (pp)`  = round(suma_original, 1),
            `Suma de saltos máximos suavizado (pp)` = round(suma_suavizado, 1),
            `Muestra mínima` = muestra_minima) %>%
  arrange(desc(`Suma de saltos máximos original (pp)`))

print(ranking_saltos, n = 15, width = Inf)


## 4) Canton elegido: el primero del ranking ----
canton_saltos    <- ranking_saltos$Canton[1]
provincia_saltos <- ranking_saltos$Provincia[1]
print(paste("Ejemplo 2:", canton_saltos, "-", provincia_saltos))

stopifnot(nrow(filter(base_saltos, canton == canton_saltos,
                      provincia == provincia_saltos)) > 0)

diagnostico_canton <- diagnostico_cantones %>%
  filter(canton == canton_saltos, provincia == provincia_saltos)
print(diagnostico_canton, width = Inf)


## 5) Tabla: valores, saltos y muestra de los 5 indicadores en los 5 anios ----
tabla_saltos_canton <- base_saltos %>%
  filter(canton == canton_saltos, provincia == provincia_saltos) %>%
  transmute(Indicador = etiqueta, Anio = anio, Muestra = muestra_denominador,
            `Estimación original (%)`  = round(theta_dir_pct, 2),
            `Error original cero`      = ifelse(error_cero, "Sí", "No"),
            `Salto original (pp)`      = round(salto_original, 2),
            `Estimación suavizada (%)` = round(theta_fh_pct, 2),
            `Salto suavizado (pp)`     = round(salto_suavizado, 2)) %>%
  arrange(Indicador, Anio)
print(tabla_saltos_canton, n = Inf, width = Inf)


## 6) Datos del grafico en formato largo ----
datos_saltos_largo <- base_saltos %>%
  filter(canton == canton_saltos, provincia == provincia_saltos) %>%
  select(etiqueta, anio, muestra_denominador, error_cero,
         Original = theta_dir_pct, `Fay-Herriot` = theta_fh_pct) %>%
  pivot_longer(c(Original, `Fay-Herriot`), names_to = "etapa", values_to = "valor") %>%
  mutate(etapa = factor(etapa, levels = c("Original", "Fay-Herriot")),
         cero_no_estimable = (etapa == "Original") & error_cero)

limites_saltos <- datos_saltos_largo %>%
  group_by(etiqueta) %>%
  summarise(lo = 0, hi = max(valor, na.rm = TRUE) * 1.15, .groups = "drop") %>%
  pivot_longer(c(lo, hi), values_to = "y") %>%
  mutate(anio = min(datos_saltos_largo$anio))


## 7) Funcion del grafico: un panel por indicador, los anios en el eje X ----
grafico_saltos <- function(etapas, titulo) {
  d <- filter(datos_saltos_largo, etapa %in% etapas)
  ggplot(d, aes(anio, valor, colour = etapa, group = etapa)) +
    geom_blank(data = limites_saltos, aes(x = anio, y = y), inherit.aes = FALSE) +
    geom_line(linewidth = .9) +
    geom_point(aes(shape = cero_no_estimable), size = 2.6) +
    geom_text(data = filter(d, etapa == etapas[1]),
              aes(label = paste0("n=", muestra_denominador)),
              vjust = -1, size = 3.4, colour = "black", show.legend = FALSE) +
    facet_wrap(~ etiqueta, nrow = 2, scales = "free_y") +
    paletteer::scale_colour_paletteer_d("ggprism::winter_bright", name = NULL) +
    scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 4),
                       labels = c(`FALSE` = "Estimable", `TRUE` = "Error cero (no estimable)"),
                       guide = if (any(datos_saltos_largo$cero_no_estimable)) "legend" else "none",
                       name = NULL) +
    scale_x_continuous(breaks = 2021:2025, expand = expansion(mult = 0.13)) +
    scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, .05))) +
    labs(title = titulo, x = "Año", y = "Estimación del indicador (%)",
         caption = paste0("n = registros encuestados del indicador en el cantón y el año. ",
                          "Cada recuadro tiene su propia escala.")) +
    theme_minimal(base_size = 12, base_family = "serif") +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold", size = 10.5),
          plot.title = element_text(family = "serif", face = "bold", size = 17),
          plot.title.position = "plot",
          plot.caption = element_text(hjust = 0, size = 9, colour = "black"),
          plot.caption.position = "plot", legend.position = "bottom")
}


## 8) Grafico: original frente a suavizado ----
nombre_cantones <- paste0(canton_saltos, " (", provincia_saltos, ")")
g_saltos_ambos <- grafico_saltos(c("Original", "Fay-Herriot"),
                                 paste0("Dato original y Fay-Herriot: ", nombre_cantones))

print(g_saltos_ambos)
guardar_png(g_saltos_ambos, "ejemplo_2_saltos_ambos.png", 11, 7, dpi = 200)



# EJEMPLO 3: UN CANTON ESTABLE (MUESTRAS GRANDES) -----


## 1) Ranking de estabilidad: donde el suavizado cambia menos ----
ranking_estables <- base_saltos %>%
  mutate(cambio_abs = abs(theta_fh_pct - theta_dir_pct)) %>%
  group_by(provincia, canton) %>%
  summarise(muestra_minima    = suppressWarnings(min(muestra_denominador, na.rm = TRUE)),
            muestra_mediana   = median(muestra_denominador, na.rm = TRUE),
            cv_mediano        = median(cv_dir_pct, na.rm = TRUE),
            gamma_d_media = mean(gamma_d, na.rm = TRUE),
            cambio_abs_medio  = mean(cambio_abs, na.rm = TRUE),
            cambio_abs_max    = max_seguro(cambio_abs),
            .groups = "drop") %>%
  inner_join(diagnostico_cantones %>% select(provincia, canton, datos_validos, errores_cero),
             by = c("provincia", "canton")) %>%
  filter(datos_validos == 25, errores_cero == 0) %>%
  arrange(cambio_abs_medio) %>%
  transmute(Provincia = provincia, Canton = canton,
            `Muestra mínima`            = muestra_minima,
            `Muestra mediana`           = muestra_mediana,
            `CV mediano (%)`            = round(cv_mediano, 1),
            `Peso del dato original`    = round(gamma_d_media, 2),
            `Cambio absoluto medio (pp)` = round(cambio_abs_medio, 2),
            `Cambio absoluto máximo (pp)` = round(cambio_abs_max, 2))

print(ranking_estables, n = 10, width = Inf)


## 2) Canton elegido: el primero del ranking ----
canton_estable    <- ranking_estables$Canton[1]
provincia_estable <- ranking_estables$Provincia[1]
print(paste("Ejemplo 3:", canton_estable, "-", provincia_estable))

stopifnot(nrow(filter(base_saltos, canton == canton_estable,
                      provincia == provincia_estable)) > 0)

print(diagnostico_cantones %>%
        filter(canton == canton_estable, provincia == provincia_estable), width = Inf)


## 3) Tabla: valores, cambio por suavizado, peso y muestra ----
tabla_estable <- base_saltos %>%
  filter(canton == canton_estable, provincia == provincia_estable) %>%
  transmute(Indicador = etiqueta, Anio = anio, Muestra = muestra_denominador,
            `CV original (%)`          = round(cv_dir_pct, 1),
            `Estimación original (%)`  = round(theta_dir_pct, 2),
            `Estimación suavizada (%)` = round(theta_fh_pct, 2),
            `Cambio por suavizado (pp)` = round(theta_fh_pct - theta_dir_pct, 2),
            `Peso del dato original`   = round(gamma_d, 2),
            `Salto original (pp)`      = round(salto_original, 2),
            `Salto suavizado (pp)`     = round(salto_suavizado, 2)) %>%
  arrange(Indicador, Anio)
print(tabla_estable, n = Inf, width = Inf)


## 4) Comparacion: canton inestable vs canton estable ----
comparar_cantones <- function(canton, provincia, nombre) {
  base_saltos %>%
    filter(canton == !!canton, provincia == !!provincia) %>%
    summarise(Canton = nombre,
              `Muestra mediana`            = median(muestra_denominador, na.rm = TRUE),
              `CV original mediano (%)`    = round(median(cv_dir_pct, na.rm = TRUE), 1),
              `Peso medio del dato original` = round(mean(gamma_d, na.rm = TRUE), 2),
              `Cambio absoluto medio (pp)` = round(mean(abs(theta_fh_pct - theta_dir_pct), na.rm = TRUE), 2),
              `Cambio absoluto máximo (pp)` = round(max(abs(theta_fh_pct - theta_dir_pct), na.rm = TRUE), 2))
}

tabla_comparacion <- bind_rows(
  comparar_cantones(canton_saltos,   provincia_saltos,   paste0(canton_saltos, " (muestras chicas)")),
  comparar_cantones(canton_estable,  provincia_estable,  paste0(canton_estable, " (muestras grandes)")))
print(tabla_comparacion, width = Inf)


## 5) Datos del grafico en formato largo ----
datos_estable_largo <- base_saltos %>%
  filter(canton == canton_estable, provincia == provincia_estable) %>%
  select(etiqueta, anio, muestra_denominador,
         Original = theta_dir_pct, `Fay-Herriot` = theta_fh_pct) %>%
  pivot_longer(c(Original, `Fay-Herriot`), names_to = "etapa", values_to = "valor") %>%
  mutate(etapa = factor(etapa, levels = c("Original", "Fay-Herriot")))

limites_estable <- datos_estable_largo %>%
  group_by(etiqueta) %>%
  summarise(lo = 0, hi = max(valor, na.rm = TRUE) * 1.15, .groups = "drop") %>%
  pivot_longer(c(lo, hi), values_to = "y") %>%
  mutate(anio = min(datos_estable_largo$anio))


## 6) Funcion del grafico ----
grafico_estable <- function(etapas, titulo) {
  d <- filter(datos_estable_largo, etapa %in% etapas)
  ggplot(d, aes(anio, valor, colour = etapa, group = etapa)) +
    geom_blank(data = limites_estable, aes(x = anio, y = y), inherit.aes = FALSE) +
    geom_line(linewidth = .9) +
    geom_point(size = 2.6) +
    geom_text(data = filter(d, etapa == etapas[1]),
              aes(label = paste0("n=", format(muestra_denominador, big.mark = ".", decimal.mark = ","))),
              vjust = -1, size = 3.2, colour = "black", show.legend = FALSE) +
    facet_wrap(~ etiqueta, nrow = 2, scales = "free_y") +
    paletteer::scale_colour_paletteer_d("ggprism::winter_bright", name = NULL) +
    scale_x_continuous(breaks = 2021:2025, expand = expansion(mult = 0.13)) +
    scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, .05))) +
    labs(title = titulo, x = "Año", y = "Estimación del indicador (%)",
         caption = paste0("n = registros encuestados del indicador en el cantón y el año. ",
                          "Cada recuadro tiene su propia escala.")) +
    theme_minimal(base_size = 12, base_family = "serif") +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(),
          strip.text = element_text(face = "bold", size = 10.5),
          plot.title = element_text(family = "serif", face = "bold", size = 17),
          plot.title.position = "plot",
          plot.caption = element_text(hjust = 0, size = 9, colour = "black"),
          plot.caption.position = "plot", legend.position = "bottom")
}


## 7) Grafico: original frente a suavizado ----
nombre_estable <- paste0(canton_estable, " (", provincia_estable, ")")
g_estable_ambos <- grafico_estable(c("Original", "Fay-Herriot"),
                                   paste0("Dato original y Fay-Herriot: ", nombre_estable))

print(g_estable_ambos)
guardar_png(g_estable_ambos, "ejemplo_3_estable_ambos.png", 11, 7, dpi = 200)



# CV ORIGINAL SEGUN LA DENSIDAD MUESTRAL DEL CANTON -----


## 1) Parametros que puedes cambiar ----
anio_fig       <- 2022            # anio del grafico
canton_alta    <- "Guayaquil";  provincia_alta <- "Guayas"   # alta densidad muestral
canton_baja    <- "Bolívar";    provincia_baja <- "Manabí"   # baja densidad muestral
limite_y       <- NA              # NA = escala automatica; o un numero (p. ej. 60) para recortar

## 2) Etiquetas y paleta ----
etiquetas_fig <- c(
  inasistencia_12_17                       = "Inasistencia escolar (12–17)",
  desempleo_general                        = "Desempleo general",
  nbi_adolescentes_12_17 = "NBI adolescente (12 a 17 años)",
  monoparental_jefatura_aproximacion       = "Monoparentalidad (aproximación)",
  pobreza_ingresos                         = "Pobreza por ingresos")

## 3) Datos ----
datos_fig <- est %>%
  filter(anio == anio_fig,
         indicador %in% names(etiquetas_fig),
         (canton == canton_alta & provincia == provincia_alta) |
           (canton == canton_baja & provincia == provincia_baja)) %>%
  mutate(grupo = factor(ifelse(canton == canton_alta, "alta", "baja"),
                        levels = c("alta", "baja"),
                        labels = c(paste0("ALTA DENSIDAD MUESTRAL\n(", canton_alta, ")"),
                                   paste0("BAJA DENSIDAD MUESTRAL\n(", canton_baja, ")"))),
         ind = factor(unname(etiquetas_fig[indicador]), levels = unname(etiquetas_fig)),
         cv_original = ifelse(ee_dir_pp <= 1e-10, NA_real_, cv_dir_pct))

stopifnot(nrow(datos_fig) == 10)   # 2 cantones x 5 indicadores

tabla_fig <- datos_fig %>%
  arrange(grupo, ind) %>%
  transmute(Canton = canton, Indicador = ind, Muestra = muestra_denominador,
            `Valor original (%)` = round(theta_dir_pct, 2),
            `Error estándar (pp)` = round(ee_dir_pp, 2),
            `CV original (%)`    = round(cv_original, 1))
print(tabla_fig, n = Inf, width = Inf)

if (any(is.na(datos_fig$cv_original)))
  warning("Hay CV originales sin calcular (error cero): saldran como 's/d'. Prueba otro anio.")

ymax_fig <- if (is.na(limite_y)) {
  max(datos_fig$cv_original, na.rm = TRUE) * 1.25
} else limite_y

## 4) Funcion del grafico ----
# Sobre cada barra: el CV y, debajo, la muestra (n) del denominador de ese indicador.
grafico_cv_densidad <- function(titulo, nota) {
  d <- datos_fig %>%
    mutate(cv = cv_original,
           cv_barra = pmin(coalesce(cv, 0), ymax_fig),
           etiqueta_cv = ifelse(is.na(cv), "s/d",
                                paste0(format(round(cv, 1), nsmall = 1, decimal.mark = ","), "%")),
           etiqueta = paste0(etiqueta_cv, "\nn = ",
                             formatC(muestra_denominador, format = "d", big.mark = ".", decimal.mark = ",")))
  n_recortadas <- sum(d$cv > ymax_fig, na.rm = TRUE)
  nota_extra <- if (n_recortadas > 0)
    paste0("\nHay ", n_recortadas, " barra(s) recortada(s) en ", round(ymax_fig),
           " %; su valor real está en la etiqueta.") else ""
  
  ggplot(d, aes(grupo, cv_barra, fill = ind)) +
    geom_col(position = position_dodge(.85), width = .8,
             colour = "grey15", linewidth = .3) +
    geom_text(aes(label = etiqueta), position = position_dodge(.85),
              vjust = -.3, size = 3.2, lineheight = .9, family = "serif") +
    paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet", name = NULL) +
    scale_y_continuous(labels = function(x) paste0(x, "%"),
                       expand = expansion(mult = c(0, .02))) +
    coord_cartesian(ylim = c(0, ymax_fig)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(title = titulo,
         x = "Grupo de cantones", y = "Coeficiente de variación (CV %)",
         caption = paste0(nota, nota_extra)) +
    theme_minimal(base_size = 13, base_family = "serif") +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "grey92"),
          axis.line = element_line(colour = "grey20"),
          axis.text.x = element_text(face = "bold", size = 11),
          plot.title = element_text(family = "serif", face = "bold", size = 18),
          plot.title.position = "plot",
          plot.caption = element_text(hjust = 0, size = 9, lineheight = 1.4, colour = "black"),
          plot.caption.position = "plot",
          plot.margin = margin(15, 25, 10, 25), legend.position = "bottom")
}

## 5) Grafico ----
nota_orig <- paste0("CV original = error estándar directo ÷ valor original × 100. Año ", anio_fig,
                    ".\nn = muestra (registros del denominador de cada indicador) en el cantón. ",
                    "\ns/d = sin dato (error original cero: el CV no se puede calcular).")

g_figB_original <- grafico_cv_densidad(
  paste0("CV original por densidad muestral del cantón, ", anio_fig), nota_orig)

print(g_figB_original)
guardar_png(g_figB_original, "figB_cv_densidad_original.png", 12, 7.2, dpi = 200)


# CV MAYOR A 30 %: ORIGINAL, GVF Y FAY-HERRIOT ----------------------------------

# CV = error / valor * 100. Solo se calcula si el valor es mayor que 0.
# Un CV original bajo no siempre es precision: con pocas zonas encuestadas el error sale muy bajo o 0.
# Por eso el original se separa con los criterios del INEC (2025a, pp. 22-23), muestra >= 60 y grados de libertad >= 9, mas error mayor que 0 (un error de 0 indica falta de variacion en la muestra; Corral et al., 2022, p. 19, advierte que ocurre con poca muestra).
cv30 <- read_excel(ruta_excel, sheet = "Comparacion", guess_max = 5000) %>%
  mutate(
    Indicador = unname(c(
      pobreza_ingresos = "Pobreza",
      nbi_adolescentes_12_17 = "NBI adolescente",
      monoparental_jefatura_aproximacion = "Monoparentalidad",
      inasistencia_12_17 = "Inasistencia",
      desempleo_general = "Desempleo")[indicador]),
    grupo = case_when(is.na(theta_dir_pct) ~ "Sin muestra",
                      theta_dir_pct == 0   ~ "Dato directo 0 %",
                      TRUE                      ~ "Dato mayor que 0"),
    confiable = coalesce(cumple_muestra & cumple_gl & ee_dir_pp > 1e-10, FALSE))
cv30_dato <- filter(cv30, grupo == "Dato mayor que 0")

# Agrega una fila con el total de los cinco indicadores
con_total <- function(d, f) {
  bind_rows(d %>% group_by(Indicador) %>% f(), d %>% f() %>% mutate(Indicador = "TOTAL"))
}

# Tabla 1. Los tres pasos, en las mismas areas (dato directo mayor que 0)
cv30_pasos <- con_total(cv30_dato, \(x) summarise(x,
  areas = n(),
  original = sum(cv_dir_pct > 30), gvf = sum(cv_gvf_pct > 30),
  fay_herriot = sum(cv_fh_pct > 30), .groups = "drop")) %>%
  mutate(original_pct = round(100 * original / areas, 1),
         gvf_pct = round(100 * gvf / areas, 1),
         fay_herriot_pct = round(100 * fay_herriot / areas, 1))

# Tabla 2. El CV original por dentro: cuales son confiables de verdad
cv30_original <- con_total(cv30, \(x) summarise(x,
  total = n(),
  confiable_cv_hasta_30 = sum(confiable & grupo == "Dato mayor que 0" & cv_dir_pct <= 30, na.rm = TRUE),
  confiable_cv_mayor_30 = sum(confiable & grupo == "Dato mayor que 0" & cv_dir_pct > 30, na.rm = TRUE),
  no_confiable_cv_hasta_30 = sum(!confiable & grupo == "Dato mayor que 0" & cv_dir_pct <= 30, na.rm = TRUE),
  no_confiable_cv_mayor_30 = sum(!confiable & grupo == "Dato mayor que 0" & cv_dir_pct > 30, na.rm = TRUE),
  dato_0 = sum(grupo == "Dato directo 0 %"),
  sin_muestra = sum(grupo == "Sin muestra"), .groups = "drop"))

# Tabla 5. Fay-Herriot: todas las estimaciones, segun el tipo de caso
cv30_fh <- cv30 %>%
  group_by(Indicador, grupo) %>%
  summarise(casos = n(), fh_mayor_30 = sum(cv_fh_pct > 30), .groups = "drop") %>%
  bind_rows(cv30 %>% group_by(grupo) %>%
              summarise(casos = n(), fh_mayor_30 = sum(cv_fh_pct > 30), .groups = "drop") %>%
              mutate(Indicador = "TOTAL"))

# Tabla 6. Fay-Herriot por anio
cv30_anio <- cv30 %>%
  group_by(Indicador, anio) %>%
  summarise(fh_mayor_30 = sum(cv_fh_pct > 30), .groups = "drop") %>%
  pivot_wider(names_from = anio, values_from = fh_mayor_30)

# Lista de los casos con CV Fay-Herriot mayor a 30 % (queda como objeto, sin imagen)
cv30_lista <- cv30 %>%
  filter(cv_fh_pct > 30) %>%
  transmute(Indicador, provincia, canton, anio, grupo, muestra_denominador, grados_libertad,
            theta_dir_pct, cv_dir_pct, cv_gvf_pct, theta_fh_pct, rmse_fh_pp, cv_fh_pct) %>%
  arrange(Indicador, desc(cv_fh_pct))

# Tabla 3. El CV original por dentro: por que no es confiable
# Cada caso se cuenta una sola vez, en el primer motivo que cumple.
cv30_motivo <- cv30_dato %>%
  mutate(cv_original = if_else(cv_dir_pct <= 30, "CV hasta 30 %", "CV mayor a 30 %"),
         motivo = case_when(
           ee_dir_pp <= 1e-10 ~ "error_0",
           muestra_denominador < 60 ~ "muestra_menor_60",
           grados_libertad < 9 ~ "gl_menor_9",
           TRUE ~ "cumple_todo"))
contar_motivo <- function(d) {
  summarise(d, casos = n(),
            cumple_todo = sum(motivo == "cumple_todo"),
            no_cumple = sum(motivo != "cumple_todo"),
            error_0 = sum(motivo == "error_0"),
            muestra_menor_60 = sum(motivo == "muestra_menor_60"),
            gl_menor_9 = sum(motivo == "gl_menor_9"), .groups = "drop")
}
cv30_motivo_tabla <- bind_rows(
  cv30_motivo %>% group_by(cv_original, Indicador) %>% contar_motivo(),
  cv30_motivo %>% group_by(cv_original) %>% contar_motivo() %>% mutate(Indicador = "TOTAL")) %>%
  arrange(cv_original, Indicador == "TOTAL")

# Tabla 4. Cuantos incumplen cada criterio (un caso puede estar en varios)
cv30_incumple <- cv30_motivo %>%
  group_by(cv_original) %>%
  summarise(casos = n(),
            con_error_0 = sum(ee_dir_pp <= 1e-10),
            con_muestra_menor_60 = sum(muestra_denominador < 60),
            con_gl_menor_9 = sum(grados_libertad < 9),
            con_muestra_y_gl = sum(muestra_denominador < 60 & grados_libertad < 9),
            .groups = "drop")

# Tablas 7 y 8. Aporte del modelo segun el tamano de muestra (tabla 7: todos los indicadores; tabla 8: por indicador)
# Error mediano que entra al modelo (GVF) y error mediano final, peso mediano de la encuesta y casos con CV mayor a 30 %.
# Sin muestra solo hay Fay-Herriot.
# El CV original y el de la GVF solo se cuentan con dato directo mayor que 0.
cv30_tramo <- cv30 %>%
  mutate(n_registros = coalesce(muestra_denominador, 0),
         Tramo = cut(n_registros, c(-1, 0, 59, 150, 300, 1000, Inf),
                     labels = c("Sin muestra", "1 a 59", "60 a 150", "151 a 300",
                                "301 a 1000", "Más de 1000")))
resumir_aporte <- function(d) {
  summarise(d, casos = n(),
            con_dato_mayor_0 = sum(grupo == "Dato mayor que 0"),
            original_mayor_30 = sum(cv_dir_pct > 30 & grupo == "Dato mayor que 0", na.rm = TRUE),
            gvf_mayor_30 = sum(cv_gvf_pct > 30 & grupo == "Dato mayor que 0", na.rm = TRUE),
            fh_mayor_30_con_dato = sum(cv_fh_pct > 30 & grupo == "Dato mayor que 0"),
            fh_mayor_30_todos = sum(cv_fh_pct > 30),
            ee_gvf_mediana_pp = round(median(ee_gvf_pp, na.rm = TRUE), 2),
            rmse_fh_mediana_pp = round(median(rmse_fh_pp), 2),
            gamma_d_mediana = round(median(gamma_d), 2), .groups = "drop")
}
cv30_aporte <- cv30_tramo %>% group_by(Tramo) %>% resumir_aporte()
cv30_aporte_indicador <- cv30_tramo %>% group_by(Indicador, Tramo) %>% resumir_aporte()

# Dibuja una tabla como imagen: se ve en Plots y se guarda como PNG.
# La letra "serif" es Times New Roman en Windows.
#   d = tabla, titulo y nota = textos, nombre = archivo, ancho = pulgadas
tabla_imagen <- function(d, titulo, nombre, ancho, nota = NULL) {
  d <- as.data.frame(d)
  textos <- lapply(d, \(x) if (is.numeric(x))
    ifelse(is.na(x), "-", format(x, big.mark = " ", decimal.mark = ".", trim = TRUE,
                                 scientific = FALSE, drop0trailing = TRUE)) else as.character(x))
  encabezado <- stringr::str_wrap(names(d), 12)
  largo <- mapply(\(x, e) max(nchar(x), max(nchar(strsplit(e, "
")[[1]]))), textos, encabezado)
  ancho_col <- (largo + 3) / sum(largo + 3)
  ancho_col <- unname(ancho_col)
  centro <- cumsum(ancho_col) - ancho_col / 2
  n <- nrow(d)
  alto_enc <- 0.5 + 0.55 * max(lengths(strsplit(encabezado, "
")))
  celdas <- do.call(rbind, lapply(seq_along(textos), \(k) data.frame(
    x = centro[k], ancho = ancho_col[k], fila = seq_len(n), texto = textos[[k]],
    row.names = NULL, total = as.character(d[[1]]) == "TOTAL" | (names(d)[min(2, ncol(d))] == "Indicador" &
                                                as.character(d[[min(2, ncol(d))]]) == "TOTAL"))))
  cabecera <- data.frame(x = centro, ancho = ancho_col, texto = encabezado)
  lineas <- c(-0.5 + alto_enc, -0.5, -n - 0.5)
  filas_total <- sort(unique(celdas$fila[celdas$total]))
  inicio_total <- filas_total[!(filas_total - 1) %in% filas_total]
  g <- ggplot() +
    geom_segment(data = data.frame(y = lineas), aes(x = 0, xend = 1, y = y, yend = y),
                 colour = "black", linewidth = 0.6) +
    geom_segment(data = data.frame(y = 0.5 - inicio_total), aes(x = 0, xend = 1, y = y, yend = y),
                 colour = "black", linewidth = 0.25) +
    geom_text(data = cabecera, aes(x, -0.5 + alto_enc / 2, label = texto), colour = "black",
              fontface = "bold", size = 3.7, lineheight = 0.9, family = "serif") +
    geom_text(data = celdas, aes(x, -fila, label = texto, fontface = ifelse(total, "bold", "plain")),
              colour = "black", size = 3.8, family = "serif") +
    scale_x_continuous(limits = c(0, 1), expand = c(0.01, 0.01)) +
    labs(title = titulo, caption = if (is.null(nota)) NULL else stringr::str_wrap(nota, ancho * 13)) +
    theme_void(base_family = "serif") +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          plot.title = element_text(face = "bold", size = 14, margin = margin(b = 8)),
          plot.caption = element_text(hjust = 0, size = 9, colour = "black", margin = margin(t = 8)),
          plot.margin = margin(12, 12, 12, 12))
  print(g)
  guardar_png(g, nombre, ancho, 1.3 + 0.28 * (n + alto_enc) + if (is.null(nota)) 0 else 0.35, dpi = 200,
              carpeta = carpeta_tablas)
  invisible(g)
}

tabla_imagen(
  cv30_pasos %>% transmute(Indicador, `Áreas` = areas, `Original > 30 %` = original, `Original (%)` = original_pct,
                           `GVF > 30 %` = gvf, `GVF (%)` = gvf_pct,
                           `Fay-Herriot > 30 %` = fay_herriot, `Fay-Herriot (%)` = fay_herriot_pct),
  "CV mayor a 30 % en cada paso", "tabla_1_cv_tres_pasos.png", 10,
  "Solo cantón-año con dato directo mayor que 0. CV = error / valor x 100.")
tabla_imagen(
  cv30_original %>% transmute(Indicador, Total = total,
                              `Confiable, CV hasta 30 %` = confiable_cv_hasta_30,
                              `Confiable, CV mayor a 30 %` = confiable_cv_mayor_30,
                              `No confiable, CV hasta 30 %` = no_confiable_cv_hasta_30,
                              `No confiable, CV mayor a 30 %` = no_confiable_cv_mayor_30,
                              `Dato 0 %` = dato_0, `Sin muestra` = sin_muestra),
  "El dato original por dentro", "tabla_2_original_detalle.png", 10.5,
  "Confiable: muestra de 60 o más registros, 9 o más grados de libertad (INEC, 2025a) y error mayor que 0.")
tabla_imagen(
  cv30_motivo_tabla %>% transmute(`CV original` = cv_original, Indicador, Casos = casos,
                                  `Cumple todo` = cumple_todo, `No cumple` = no_cumple, `Error = 0` = error_0,
                                  `Muestra < 60` = muestra_menor_60, `Grados de libertad < 9` = gl_menor_9),
  "Por qué el CV original no es confiable", "tabla_3_original_motivo.png", 10.5,
  "Solo dato directo mayor que 0. Cada caso se cuenta una vez, en el primer motivo que cumple (de izquierda a derecha).")
tabla_imagen(
  cv30_incumple %>% transmute(`CV original` = cv_original, Casos = casos, `Error = 0` = con_error_0,
                              `Muestra < 60` = con_muestra_menor_60, `Grados de libertad < 9` = con_gl_menor_9,
                              `Muestra y grados de libertad` = con_muestra_y_gl),
  "Casos que incumplen cada criterio", "tabla_4_original_incumple.png", 9,
  "Un caso puede estar en varias columnas.")
tabla_imagen(
  cv30_fh %>% transmute(Indicador, Grupo = grupo, Casos = casos, `Fay-Herriot > 30 %` = fh_mayor_30),
  "Fay-Herriot: CV mayor a 30 % según el tipo de caso", "tabla_5_fh_tipo_caso.png", 8)
tabla_imagen(cv30_anio, "Fay-Herriot: CV mayor a 30 % por año", "tabla_6_fh_anio.png", 7.5,
             "De 86 cantones por indicador y año.")
tabla_imagen(
  cv30_aporte %>% transmute(`Registros` = as.character(Tramo), Casos = casos, `Con dato > 0` = con_dato_mayor_0,
                            `Original > 30 %` = original_mayor_30, `GVF > 30 %` = gvf_mayor_30,
                            `Fay-Herriot > 30 % (dato > 0)` = fh_mayor_30_con_dato,
                            `Fay-Herriot > 30 % (todos)` = fh_mayor_30_todos,
                            `Error GVF (pp)` = ee_gvf_mediana_pp, `Error Fay-Herriot (pp)` = rmse_fh_mediana_pp,
                            `Peso de la encuesta` = gamma_d_mediana),
  "Aporte del modelo según el tamaño de muestra", "tabla_7_aporte_muestra.png", 12.5,
  "Errores y peso: medianas. Los cinco indicadores juntos.")
tabla_imagen(
  cv30_aporte_indicador %>% transmute(Indicador, Registros = as.character(Tramo), Casos = casos,
                            `Original > 30 %` = original_mayor_30, `GVF > 30 %` = gvf_mayor_30,
                            `Fay-Herriot > 30 % (dato > 0)` = fh_mayor_30_con_dato,
                            `Fay-Herriot > 30 % (todos)` = fh_mayor_30_todos,
                            `Error GVF (pp)` = ee_gvf_mediana_pp, `Error Fay-Herriot (pp)` = rmse_fh_mediana_pp,
                            `Peso de la encuesta` = gamma_d_mediana),
  "Aporte del modelo según el tamaño de muestra, por indicador", "tabla_8_aporte_muestra_indicador.png", 12.5,
  "Errores y peso: medianas.")
# Tabla 9. Casos de la encuesta evaluados por indicador y anio
# Registros del denominador de cada indicador en los cantones de la Costa, sin factores de expansion.
# No se suman entre anios (la ENEMDU repite hogares) ni entre indicadores (son las mismas personas).
unidad_indicador <- c(
  "Pobreza" = "Personas con dato de pobreza",
  "NBI adolescente" = "Adolescentes de 12 a 17 con NBI clasificado",
  "Desempleo" = "Personas de la PEA",
  "Inasistencia" = "Adolescentes de 12 a 17",
  "Monoparentalidad" = "Hogares")
casos_por_anio <- cv30 %>%
  group_by(Indicador, anio) %>%
  summarise(casos = sum(muestra_denominador, na.rm = TRUE),
            cantones = sum(muestra_denominador > 0, na.rm = TRUE), .groups = "drop")
tabla_imagen(
  casos_por_anio %>%
    select(Indicador, anio, casos) %>%
    pivot_wider(names_from = anio, values_from = casos) %>%
    mutate(`Qué se cuenta` = unname(unidad_indicador[Indicador]), .after = Indicador),
  "Casos de la encuesta evaluados por indicador y año", "tabla_9_casos_por_anio.png", 10.5,
  paste("Registros encuestados en los cantones de la Costa, sin factores de expansión. No se suman entre",
        "años, porque la ENEMDU repite hogares, ni entre indicadores."))
# Tabla 10. Cantones con muestra por indicador y anio (de 86 cantones)
tabla_imagen(
  casos_por_anio %>%
    select(Indicador, anio, cantones) %>%
    pivot_wider(names_from = anio, values_from = cantones),
  "Cantones con muestra por indicador y año (de 86)", "tabla_10_cantones_con_muestra.png", 7.5)

# Tabla 11. Error original y error con la GVF segun el tamano de muestra
# Solo canton-anio con muestra. El error original de cero no es precision.
tabla_imagen(
  cv30_tramo %>% filter(n_registros > 0) %>% group_by(Tramo) %>%
    summarise(casos = n(), cero = sum(ee_dir_pp <= 1e-10),
              original = round(median(ee_dir_pp), 2),
              gvf = round(median(ee_gvf_pp), 2),
              sube = sum(ee_gvf_pp > ee_dir_pp), .groups = "drop") %>%
    transmute(Registros = as.character(Tramo), Casos = casos, `Con error original de cero` = cero,
              `Error original (pp)` = original, `Error GVF (pp)` = gvf,
              `Casos en que la GVF es mayor` = sube),
  "Error original y error con la GVF según el tamaño de muestra", "tabla_11_varianza_asignada.png", 9,
  "Errores: medianas en puntos porcentuales. Los cinco indicadores juntos.")
# La lista de los casos con CV Fay-Herriot mayor a 30 % queda en el objeto cv30_lista.

g_cv30 <- cv30_pasos %>%
  filter(Indicador != "TOTAL") %>%
  select(Indicador, Original = original_pct, GVF = gvf_pct, `Fay-Herriot` = fay_herriot_pct) %>%
  pivot_longer(-Indicador, names_to = "etapa", values_to = "pct") %>%
  mutate(etapa = factor(etapa, levels = c("Original", "GVF", "Fay-Herriot"))) %>%
  ggplot(aes(Indicador, pct, fill = etapa)) +
  geom_col(position = position_dodge(0.8), width = 0.7) +
  geom_text(aes(label = paste0(round(pct), "%")), position = position_dodge(0.8),
            vjust = -0.4, size = 3.2) +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  labs(x = NULL, y = "% de áreas con CV mayor a 30 %", fill = NULL,
       title = "Áreas con CV mayor a 30 % en cada paso",
       subtitle = "Solo cantón-año con dato directo mayor que 0") +
  theme_minimal(base_family = "serif") + theme(plot.background = element_rect(fill = "white", colour = NA), legend.position = "top")
print(g_cv30)
guardar_png(g_cv30, "7_cv_mayor_30_tres_pasos.png", 10, 5.5, dpi = 200)



# Tabla 12. Resumen de precision de las estimaciones directas, por indicador -----
# Una sola tabla para el capitulo 3 (seccion "Coeficiente de variacion y tamano de muestra").
# Solo canton-anio con muestra. Muestra: registros del denominador. Grados de libertad: criterio del INEC (2025a, p. 22).
# Error estandar: mediana en puntos porcentuales y casos con error de cero.
# CV = error / valor x 100: solo con dato mayor que 0 y error mayor que 0 (con dato 0 o error 0 no se puede interpretar).
resumen_precision <- con_total(
  cv30 %>% filter(grupo != "Sin muestra"),
  \(x) summarise(x,
    con_muestra   = n(),
    muestra_m60   = sum(muestra_denominador < marca_muestra),
    muestra_60    = sum(muestra_denominador >= marca_muestra),
    gl_m9         = sum(grados_libertad < 9),
    gl_9          = sum(grados_libertad >= 9),
    ee_mediana    = round(median(ee_dir_pp), 2),
    ee_cero       = sum(ee_dir_pp <= 1e-10),
    cv_hasta_30   = sum(grupo == "Dato mayor que 0" & ee_dir_pp > 1e-10 & cv_dir_pct <= 30),
    cv_mayor_30   = sum(grupo == "Dato mayor que 0" & ee_dir_pp > 1e-10 & cv_dir_pct > 30),
    .groups = "drop"))
print(resumen_precision)
tabla_imagen(
  resumen_precision %>%
    transmute(Indicador,
              `Con muestra`           = con_muestra,
              `Muestra < 60`          = muestra_m60,
              `Muestra 60 o más`      = muestra_60,
              `Grados de libertad < 9`      = gl_m9,
              `Grados de libertad 9 o más`  = gl_9,
              `Error estándar mediano (pp)` = ee_mediana,
              `Error estándar de cero`      = ee_cero,
              `CV hasta 30 %`         = cv_hasta_30,
              `CV mayor a 30 %`       = cv_mayor_30),
  "Precisión de las estimaciones directas por indicador", "tabla_12_resumen_precision.png", 12.5,
  paste("Cantón-año con muestra, 2021-2025. El CV solo se cuenta con dato directo y error estándar mayores que 0.",
        "pp = puntos porcentuales."))

# Tabla 13. Canton-anio sin dato directo (NA) y con dato directo de 0 %, por indicador -----
# Sin dato: el canton-anio no tiene registros encuestados en el denominador del indicador.
# Dato 0 %: hay muestra, pero ningun registro cumple la condicion del indicador.
resumen_ceros_na <- con_total(cv30, \(x) summarise(x,
  canton_anio = n(),
  sin_dato    = sum(grupo == "Sin muestra"),
  dato_0      = sum(grupo == "Dato directo 0 %"),
  dato_mayor  = sum(grupo == "Dato mayor que 0"),
  .groups = "drop"))
print(resumen_ceros_na)
tabla_imagen(
  resumen_ceros_na %>%
    transmute(Indicador,
              `Cantón-año`                    = canton_anio,
              `Sin dato directo (NA)`         = sin_dato,
              `Dato directo 0 %`              = dato_0,
              `Dato directo mayor que 0`      = dato_mayor),
  "Cantón-año sin dato directo y con dato directo de 0 % por indicador", "tabla_13_ceros_y_na.png", 10,
  paste("86 cantones por 5 años, 2021-2025. Sin dato directo: el cantón-año no tiene registros encuestados",
        "para el indicador. Dato directo 0 %: hay muestra, pero ningún registro cumple la condición."))

# Tabla 14. Coeficiente de variacion con el error original y con la varianza suavizada (GVF) -----
# Solo canton-anio con dato directo mayor que 0 (con dato 0 el CV no se puede calcular).
# Error original de cero: el CV sale 0 %, que no indica precision sino falta de variacion en la muestra.
# Las tres ultimas columnas dicen de donde vienen los casos con CV GVF mayor a 30 %.
cv_antes_despues <- con_total(cv30_dato %>%
  mutate(orig = case_when(ee_dir_pp <= 1e-10 ~ "error_0",
                          cv_dir_pct <= 30   ~ "hasta_30",
                          TRUE               ~ "mayor_30")),
  \(x) summarise(x,
    casos          = n(),
    orig_error_0   = sum(orig == "error_0"),
    orig_hasta_30  = sum(orig == "hasta_30"),
    orig_mayor_30  = sum(orig == "mayor_30"),
    gvf_hasta_30   = sum(cv_gvf_pct <= 30),
    gvf_mayor_30   = sum(cv_gvf_pct > 30),
    de_error_0     = sum(cv_gvf_pct > 30 & orig == "error_0"),
    de_hasta_30    = sum(cv_gvf_pct > 30 & orig == "hasta_30"),
    de_mayor_30    = sum(cv_gvf_pct > 30 & orig == "mayor_30"),
    .groups = "drop"))
print(cv_antes_despues)
tabla_imagen(
  cv_antes_despues %>%
    transmute(Indicador,
              `Estimaciones`                    = casos,
              `Original: error de cero`         = orig_error_0,
              `Original: CV hasta 30 %`         = orig_hasta_30,
              `Original: CV mayor a 30 %`       = orig_mayor_30,
              `GVF: CV hasta 30 %`              = gvf_hasta_30,
              `GVF: CV mayor a 30 %`            = gvf_mayor_30,
              `GVF > 30 % que tenían error de cero`  = de_error_0,
              `GVF > 30 % que tenían CV hasta 30 %`  = de_hasta_30,
              `GVF > 30 % que ya tenían CV mayor a 30 %` = de_mayor_30),
  "Coeficiente de variación con el error original y con la varianza suavizada (GVF)",
  "tabla_14_cv_original_gvf.png", 13,
  paste("Solo cantón-año con dato directo mayor que 0, 2021-2025. CV = error / valor x 100.",
        "Error de cero: el CV original sale 0 % por falta de variación en la muestra, no por precisión."))

# Tabla 15. Efecto de diseno y error estandar antes y despues del suavizado (GVF) -----
# El efecto de diseno y los cantones-anio de referencia (areas ancla) se leen de la Tabla 6 de resultados_fay_herriot.xlsx.
# Los errores se cuentan sobre todos los canton-anio con muestra, con el error original y con el suavizado.
ruta_resultados <- file.path(carpeta_excel, "05_FAY_HERRIOT", "resultados_fay_herriot.xlsx")
stopifnot(file.exists(ruta_resultados))
hoja_resultados <- read_excel(ruta_resultados, col_names = FALSE, .name_repair = "minimal")
fila_tabla6 <- grep("^Tabla 6", hoja_resultados[[1]])
nombre_corto <- c("Inasistencia de 12 a 17 años" = "Inasistencia", "Desempleo" = "Desempleo",
                  "Pobreza por ingresos" = "Pobreza", "NBI adolescente" = "NBI adolescente",
                  "Hogares monoparentales con menores" = "Monoparentalidad")
efecto_diseno <- hoja_resultados[fila_tabla6 + 2:6, 1:4] %>%
  setNames(c("nombre", "con_valor", "referencia", "deff")) %>%
  transmute(Indicador = unname(nombre_corto[nombre]), referencia = as.numeric(referencia),
            deff = as.numeric(deff))
stopifnot(!anyNA(efecto_diseno$Indicador), nrow(efecto_diseno) == 5)
gvf_resumen <- cv30 %>%
  filter(grupo != "Sin muestra") %>%
  group_by(Indicador) %>%
  summarise(con_muestra = n(), error_cero = sum(ee_dir_pp <= 1e-10),
            ee_orig = median(ee_dir_pp), ee_gvf = median(ee_gvf_pp), .groups = "drop") %>%
  left_join(efecto_diseno, by = "Indicador")
gvf_total <- cv30 %>% filter(grupo != "Sin muestra") %>%
  summarise(Indicador = "TOTAL", con_muestra = n(), error_cero = sum(ee_dir_pp <= 1e-10),
            ee_orig = median(ee_dir_pp), ee_gvf = median(ee_gvf_pp)) %>%
  mutate(referencia = sum(efecto_diseno$referencia), deff = NA_real_)
tabla_gvf <- bind_rows(gvf_resumen, gvf_total)
print(tabla_gvf)
tabla_imagen(
  tabla_gvf %>%
    transmute(Indicador,
              `Estimaciones con muestra`       = con_muestra,
              `Cantones-año de referencia`     = referencia,
              `Efecto de diseño`               = ifelse(is.na(deff), "-", formatC(deff, format = "f", digits = 2)),
              `Errores originales de cero`     = error_cero,
              `Error mediano original (pp)`    = formatC(ee_orig, format = "f", digits = 2),
              `Error mediano suavizado (pp)`   = formatC(ee_gvf, format = "f", digits = 2)),
  "Efecto de diseño y error estándar antes y después del suavizado",
  "tabla_15_efecto_diseno_error.png", 11,
  paste("Cantón-año con muestra, 2021-2025. Errores: medianas en puntos porcentuales (pp).",
        "Cantones-año de referencia: nueve o más grados de libertad, más de una UPM en cada estrato y error mayor que 0;",
        "con ellos se calcula el efecto de diseño de cada indicador."))

# Tabla 16. Modelo con todas las variables candidatas, por indicador -----
# Se lee de la Tabla 9 de resultados_fay_herriot.xlsx: signo esperado, coeficiente, signo obtenido, valor p y VIF de cada candidata.
fila_tabla9 <- grep("^Tabla 9", hoja_resultados[[1]])
stopifnot(length(fila_tabla9) == 1)
encabezado9 <- unlist(hoja_resultados[fila_tabla9 + 1, ])
filas9 <- hoja_resultados[(fila_tabla9 + 2):nrow(hoja_resultados), ]
fin9 <- which(is.na(filas9[[1]]))[1]
filas9 <- filas9[seq_len(if (is.na(fin9)) nrow(filas9) else fin9 - 1), !is.na(encabezado9)]
names(filas9) <- encabezado9[!is.na(encabezado9)]
candidatas <- filas9 %>%
  mutate(Coeficiente = as.numeric(Coeficiente), `Valor p` = as.numeric(`Valor p`),
         VIF = as.numeric(VIF))
stopifnot(nrow(candidatas) > 0, !anyNA(candidatas$`Valor p`))
print(candidatas)
tabla_imagen(
  candidatas %>%
    transmute(Indicador, `Variable candidata`, `Signo esperado`,
              `Coeficiente (pp)` = formatC(Coeficiente, format = "f", digits = 3),
              `Signo obtenido`,
              `Valor p` = ifelse(`Valor p` < 0.001, "<0.001", formatC(`Valor p`, format = "f", digits = 3)),
              VIF = ifelse(is.na(VIF), "-", formatC(VIF, format = "f", digits = 2))),
  "Modelo con todas las variables candidatas, por indicador", "tabla_16_seleccion_variables.png", 13,
  paste("Coeficiente: puntos porcentuales del indicador por cada punto porcentual de la variable.",
        "Valores del modelo ajustado con todas las candidatas de cada indicador.",
        "VIF = factor de inflación de la varianza."))

# Tabla 17. Coeficientes del modelo de Fay-Herriot por indicador -----
# Se lee de resultados_fay_herriot.xlsx: coeficiente y valor p de la Tabla 4 (sin la constante),
# varianza del efecto del area de la Tabla 2 y peso mediano de la encuesta de la Tabla 3.
leer_tabla_resultados <- function(numero) {
  fila <- grep(paste0("^Tabla ", numero, "[.]"), hoja_resultados[[1]])
  stopifnot(length(fila) == 1)
  encabezado <- unlist(hoja_resultados[fila + 1, ])
  filas <- hoja_resultados[(fila + 2):nrow(hoja_resultados), ]
  fin <- which(is.na(filas[[1]]))[1]
  filas <- filas[seq_len(if (is.na(fin)) nrow(filas) else fin - 1), !is.na(encabezado)]
  names(filas) <- encabezado[!is.na(encabezado)]
  filas
}
nombre_indicador <- c("Inasistencia de 12 a 17 años" = "Inasistencia educativa", "Desempleo" = "Desempleo",
                      "Pobreza por ingresos" = "Pobreza por ingresos", "NBI adolescente" = "NBI adolescente",
                      "Hogares monoparentales con menores" = "Hogares monoparentales")
nombre_auxiliar <- c(abandono_escolar = "Abandono escolar", bdh_general = "BDH general",
                     bdh_variable = "BDH variable", salario_basico = "Salario básico",
                     poblacion_urbana = "Población urbana", nacidos_sin_pareja = "Nacidos sin pareja")
varianza_area <- leer_tabla_resultados(2) %>%
  transmute(Indicador, s2u = as.numeric(`σ²_u, varianza entre áreas (pp²)`))
peso_mediano <- leer_tabla_resultados(3) %>% transmute(Indicador, peso = as.numeric(Mediana))
coeficientes_final <- leer_tabla_resultados(4) %>%
  filter(Término != "(constante)") %>%
  transmute(Indicador, Término, beta = as.numeric(beta), pvalue = as.numeric(pvalue)) %>%
  left_join(varianza_area, by = "Indicador") %>%
  left_join(peso_mediano, by = "Indicador") %>%
  group_by(Indicador) %>% mutate(primera = row_number() == 1) %>% ungroup()
stopifnot(nrow(coeficientes_final) > 0, !anyNA(coeficientes_final$beta),
          all(coeficientes_final$Indicador %in% names(nombre_indicador)),
          all(coeficientes_final$Término %in% names(nombre_auxiliar)))
print(coeficientes_final)
tabla_imagen(
  coeficientes_final %>%
    transmute(Indicador = ifelse(primera, unname(nombre_indicador[Indicador]), ""),
              `Variable auxiliar` = unname(nombre_auxiliar[Término]),
              Coeficiente = formatC(beta, format = "f", digits = 2),
              `Valor p` = ifelse(pvalue < 0.001, "< 0.001", formatC(pvalue, format = "f", digits = 3)),
              `Varianza del efecto del área (pp²)` = ifelse(primera, formatC(s2u, format = "f", digits = 2), ""),
              `Peso mediano de la encuesta` = ifelse(primera, formatC(peso, format = "f", digits = 2), "")),
  "Coeficientes del modelo de Fay-Herriot por indicador", "tabla_17_coeficientes_modelo_final.png", 11,
  paste("Coeficientes en puntos porcentuales del indicador por cada punto porcentual de la variable.",
        "pp = puntos porcentuales. BDH = Bono de Desarrollo Humano."))

# Tabla 18. Aporte de las variables auxiliares y factor de inflacion de la varianza -----
# Se lee de la Tabla 10 de resultados_fay_herriot.xlsx. Dentro de cada indicador, las variables van de mayor a menor aporte.
nombre_auxiliar_corto <- c("Abandono escolar" = "Abandono escolar", "BDH general" = "BDH general",
                           "BDH con componente variable" = "BDH variable", "Salario básico" = "Salario básico",
                           "Población urbana" = "Población urbana", "Nacidos de madres sin pareja" = "Nacidos sin pareja")
aporte_final <- leer_tabla_resultados(10) %>%
  transmute(Indicador, variable = `Variable auxiliar`, aporte = as.numeric(`Aporte (%)`),
            total = as.numeric(`Total explicado (%)`), vif = as.numeric(VIF)) %>%
  mutate(orden = match(Indicador, names(nombre_indicador))) %>%
  arrange(orden, desc(aporte)) %>%
  group_by(Indicador) %>% mutate(primera = row_number() == 1) %>% ungroup()
stopifnot(nrow(aporte_final) > 0, !anyNA(aporte_final$orden), !anyNA(aporte_final$aporte),
          all(aporte_final$variable %in% names(nombre_auxiliar_corto)))
print(aporte_final)
tabla_imagen(
  aporte_final %>%
    transmute(Indicador = ifelse(primera, unname(nombre_indicador[Indicador]), ""),
              `Variable auxiliar` = unname(nombre_auxiliar_corto[variable]),
              `Aporte (%)` = formatC(aporte, format = "f", digits = 1),
              `Total explicado (%)` = ifelse(primera, formatC(total, format = "f", digits = 1), ""),
              `Factor de inflación de la varianza` = ifelse(is.na(vif), "—", formatC(vif, format = "f", digits = 2))),
  "Aporte de las variables auxiliares y factor de inflación de la varianza", "tabla_18_aporte_variables.png", 11,
  "El factor de inflación de la varianza no se calcula en los modelos con una sola variable.")

# Tabla 19. Razon entre la suma de factores de expansion de adolescentes y la poblacion proyectada -----
# Por canton y anio: suma de los factores de expansion de los adolescentes de 12 a 17 anios (denominador de la inasistencia)
# dividida para la poblacion de 12 a 17 anios proyectada por el INEC. Razon global = suma de factores / suma de poblacion.
# Mediana, minimo y maximo: solo cantones con adolescentes encuestados.
razon_factores <- read_excel(file.path(carpeta_excel, "03_INDICADORES_DIRECTOS", "estimaciones_originales.xlsx"), guess_max = 5000) %>%
  filter(indicador == "inasistencia_12_17") %>%
  mutate(anio = as.integer(anio)) %>%
  left_join(read_excel(file.path(carpeta_excel, "01_POBLACION", "poblacion_cantonal_costa_total_12_17_2021_2025.xlsx")) %>%
              transmute(anio = as.integer(`AÑO`), codigo_canton = COD_CANTON, poblacion = `POBLACION 12-17`),
            by = c("anio", "codigo_canton")) %>%
  mutate(con_muestra = !is.na(muestra_denominador) & muestra_denominador > 0,
         factores = ifelse(con_muestra, denominador_expandido, 0),
         razon = ifelse(con_muestra, factores / poblacion, NA_real_))
stopifnot(nrow(razon_factores) == 430, !anyNA(razon_factores$poblacion))
resumir_razon <- \(x) summarise(x, cantones = n(), sin = sum(!con_muestra),
                                global = sum(factores) / sum(poblacion), mediana = median(razon, na.rm = TRUE),
                                minimo = min(razon, na.rm = TRUE), maximo = max(razon, na.rm = TRUE), .groups = "drop")
tabla_razon <- bind_rows(razon_factores %>% group_by(Año = as.character(anio)) %>% resumir_razon(),
                         razon_factores %>% resumir_razon() %>% mutate(Año = "TOTAL"))
print(tabla_razon)
tabla_imagen(
  tabla_razon %>%
    transmute(Año, Cantones = cantones, `Sin adolescentes encuestados` = sin,
              `Razón global` = formatC(global, format = "f", digits = 2),
              Mediana = formatC(mediana, format = "f", digits = 2),
              `Mínimo` = formatC(minimo, format = "f", digits = 3),
              `Máximo` = formatC(maximo, format = "f", digits = 2)),
  "Razón entre los factores de expansión de los adolescentes y la población proyectada", "tabla_19_razon_factores_expansion.png", 9,
  paste("Razón = suma de los factores de expansión de los adolescentes de 12 a 17 años / población de 12 a 17 años proyectada por el INEC.",
        "\nMediana, mínimo y máximo: cantones con adolescentes encuestados. TOTAL = 2021-2025."))

# ==============================================================================
# PESO DE LA ENCUESTA Y ERROR ANTES Y DESPUES DEL FAY-HERRIOT -----
# ==============================================================================
# Mismo estilo que los graficos del CV (paleta, cajas y puntos de la seccion anterior).
tema_cajas <- theme_minimal(base_size = 13, base_family = "serif") +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA),
        panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "grey92"),
        axis.line = element_line(colour = "grey20"),
        plot.title = element_text(family = "serif", face = "bold", size = 21),
        plot.title.position = "plot",
        plot.caption = element_text(hjust = 0, size = 9.5, lineheight = 1.4, colour = "black"),
        plot.caption.position = "plot",
        plot.margin = margin(15, 25, 10, 25), legend.position = "bottom")
cajas_por_grupo <- function(datos, eje_x, eje_y) {
  ggplot(datos, aes(grupo, valor, fill = ind7)) +
    geom_point(aes(colour = ind7), position = position_jitterdodge(jitter.width = .15, dodge.width = .8),
               size = 1, alpha = .6, show.legend = FALSE) +
    geom_boxplot(position = position_dodge(.8), width = .7, linewidth = .4, outlier.shape = NA) +
    paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet", name = NULL) +
    paletteer::scale_colour_paletteer_d("ggthemes::excel_Violet", guide = "none") +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(x = eje_x, y = eje_y) + tema_cajas
}

## Peso de la encuesta segun el tamano de muestra ----
# Solo cantón-año con muestra; los que no tienen muestra tienen peso 0.
d_peso <- est %>%
  filter(indicador %in% orden_g7, !is.na(theta_dir_pct), muestra_denominador > 0) %>%
  mutate(ind7 = factor(unname(etiquetas_g7[indicador]), levels = unname(etiquetas_g7[orden_g7])),
         grupo = factor(ifelse(muestra_denominador >= marca_muestra, "60 o más", "Menos de 60"),
                        levels = c("Menos de 60", "60 o más")),
         valor = gamma_d)
print(d_peso %>% group_by(ind7, grupo) %>%
        summarise(casos = n(), peso_mediano = median(valor), .groups = "drop"), n = Inf)
g_peso <- cajas_por_grupo(d_peso, "Tamaño de la muestra (registros)", "Peso de la encuesta (γ)") +
  scale_y_continuous(breaks = seq(0, 1, .2), limits = c(0, 1), expand = expansion(mult = c(0, .03))) +
  labs(title = "Peso de la encuesta en la estimación final, según el tamaño de muestra",
       caption = paste0("Cada punto es un cantón-año con muestra. Peso = σ²u ÷ (σ²u + ψ); 1 = solo la encuesta, 0 = solo las variables auxiliares.\n",
                        "La línea de la caja es la mediana. Los cantones-año sin muestra tienen peso 0 y no se dibujan."))
guardar_png(g_peso, "8_peso_encuesta_muestra.png", 11, 6.2, dpi = 200)

## Error antes y despues del Fay-Herriot ----
# Antes: error con la varianza suavizada (GVF), solo con muestra. Despues: raiz del ECM del Fay-Herriot.
d_error <- bind_rows(
  est %>% filter(indicador %in% orden_g7, !is.na(theta_dir_pct), muestra_denominador > 0) %>%
    transmute(indicador, grupo = "Con muestra:\nantes (varianza suavizada)", valor = ee_gvf_pp),
  est %>% filter(indicador %in% orden_g7, !is.na(theta_dir_pct), muestra_denominador > 0) %>%
    transmute(indicador, grupo = "Con muestra:\ndespués (Fay-Herriot)", valor = rmse_fh_pp),
  est %>% filter(indicador %in% orden_g7, is.na(theta_dir_pct) | muestra_denominador == 0) %>%
    transmute(indicador, grupo = "Sin muestra:\ndespués (solo sintética)", valor = rmse_fh_pp)) %>%
  mutate(ind7 = factor(unname(etiquetas_g7[indicador]), levels = unname(etiquetas_g7[orden_g7])),
         grupo = factor(grupo, levels = c("Con muestra:\nantes (varianza suavizada)",
                                          "Con muestra:\ndespués (Fay-Herriot)",
                                          "Sin muestra:\ndespués (solo sintética)")))
stopifnot(!anyNA(d_error$valor))
resumen_error <- d_error %>% group_by(ind7, grupo) %>%
  summarise(casos = n(), error_mediano = median(valor), .groups = "drop")
print(resumen_error, n = Inf)
limite_error <- 20
n_fuera_error <- sum(d_error$valor > limite_error)
g_error <- cajas_por_grupo(d_error, NULL, "Error estándar (pp)") +
  scale_y_continuous(breaks = seq(0, limite_error, 5), expand = expansion(mult = c(0, .03))) +
  coord_cartesian(ylim = c(0, limite_error)) +
  labs(title = "Error estándar antes y después del modelo de Fay-Herriot, por indicador",
       caption = paste0("Cada punto es un cantón-año. Antes: error con la varianza suavizada; después: raíz del error cuadrático medio del Fay-Herriot.\n",
                        "La línea de la caja es la mediana. La escala se recorta en ", limite_error, " pp; ", n_fuera_error,
                        " cantón-año quedan fuera del dibujo, pero cuentan en las cajas. pp = puntos porcentuales."))
guardar_png(g_error, "9_error_antes_despues_fay_herriot.png", 11, 6.2, dpi = 200)

# ==============================================================================
# GRAFICOS QUE ACOMPANAN A LAS TABLAS DEL CAPITULO -----
# ==============================================================================
nombre_largo_ind <- c(Inasistencia = "Inasistencia educativa", Desempleo = "Desempleo",
                      Pobreza = "Pobreza por ingresos", `NBI adolescente` = "NBI adolescente",
                      Monoparentalidad = "Hogares monoparentales")
orden_ind <- unname(nombre_largo_ind)
tema_barras <- tema_cajas + theme(panel.grid.major.x = element_blank(), legend.title = element_blank())

## Clasificacion de las estimaciones directas (acompana a la tabla_2) ----
clases <- c("Confiable, CV hasta 30%", "Confiable, CV mayor a 30%", "No confiable, CV hasta 30%",
            "No confiable, CV mayor a 30%", "Valor de 0%", "Sin muestra")
clasificacion_largo <- cv30_original %>%
  filter(Indicador != "TOTAL") %>%
  transmute(Indicador = factor(unname(nombre_largo_ind[Indicador]), levels = rev(orden_ind)),
            c1 = confiable_cv_hasta_30, c2 = confiable_cv_mayor_30, c3 = no_confiable_cv_hasta_30,
            c4 = no_confiable_cv_mayor_30, c5 = dato_0, c6 = sin_muestra) %>%
  pivot_longer(-Indicador, names_to = "Clase", values_to = "casos") %>%
  mutate(Clase = factor(clases[as.integer(sub("c", "", Clase))], levels = clases),
         color_texto = texto_contraste(length(clases))[as.integer(Clase)])
stopifnot(nrow(clasificacion_largo) == 30, !anyNA(clasificacion_largo$Indicador))
g_clasificacion <- ggplot(clasificacion_largo, aes(casos, Indicador, fill = Clase)) +
  geom_col(width = .7, colour = "grey15", linewidth = .2, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(casos >= 20, casos, ""), colour = color_texto, group = Clase),
            position = position_stack(vjust = .5, reverse = TRUE), size = 3.3, show.legend = FALSE) +
  scale_colour_identity() +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  scale_x_continuous(breaks = seq(0, 450, 50), expand = expansion(mult = c(0, .02))) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Clasificación de las estimaciones directas por indicador", x = "Cantones-año (430 por indicador)", y = NULL,
       caption = "Confiable: muestra de 60 o más registros, 9 o más grados de libertad y error mayor que 0. CV = coeficiente de variación.") +
  tema_barras + theme(panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_clasificacion, "10_clasificacion_estimaciones_directas.png", 11, 5.5, dpi = 200)

## Criterios que incumplen las estimaciones directas (acompana a la tabla_4) ----
criterios <- c("Error estándar de cero", "Menos de 60 observaciones", "Menos de 9 grados de libertad",
               "Menos de 60 observaciones y de 9 grados de libertad")
incumple_largo <- cv30_incumple %>%
  transmute(cv = ifelse(cv_original == "CV hasta 30 %", "CV original hasta 30%", "CV original mayor a 30%"),
            k1 = con_error_0, k2 = con_muestra_menor_60, k3 = con_gl_menor_9, k4 = con_muestra_y_gl) %>%
  pivot_longer(-cv, names_to = "Criterio", values_to = "casos") %>%
  mutate(Criterio = factor(str_wrap(criterios[as.integer(sub("k", "", Criterio))], 24), levels = str_wrap(criterios, 24)))
stopifnot(nrow(incumple_largo) == 8)
g_incumple <- ggplot(incumple_largo, aes(Criterio, casos, fill = cv)) +
  geom_col(position = position_dodge(.8), width = .7, colour = "grey15", linewidth = .2) +
  geom_text(aes(label = casos), position = position_dodge(.8), vjust = -.4, size = 3.6) +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  scale_y_continuous(expand = expansion(mult = c(0, .08))) +
  labs(title = "Estimaciones directas que incumplen cada criterio, según su CV original", x = NULL, y = "Estimaciones",
       caption = "Solo estimaciones con valor directo mayor que 0. Una estimación puede incumplir varios criterios.") +
  tema_barras
guardar_png(g_incumple, "11_criterios_incumplidos.png", 11, 5.5, dpi = 200)

## Error estandar antes y despues del suavizado (acompana a la tabla_15) ----
error_suavizado_largo <- tabla_gvf %>%
  filter(Indicador != "TOTAL") %>%
  transmute(Indicador = factor(unname(c(Inasistencia = "Inasistencia educativa", Desempleo = "Desempleo",
                                        Pobreza = "Pobreza por ingresos", `NBI adolescente` = "NBI adolescente",
                                        Monoparentalidad = "Hogares monoparentales")[Indicador]), levels = orden_ind),
            deff, original = ee_orig, suavizado = ee_gvf) %>%
  pivot_longer(c(original, suavizado), names_to = "Error", values_to = "pp") %>%
  mutate(Error = ifelse(Error == "original", "Error mediano original", "Error mediano suavizado"))
stopifnot(nrow(error_suavizado_largo) == 10, !anyNA(error_suavizado_largo$Indicador))
g_error_suavizado <- ggplot(error_suavizado_largo, aes(Indicador, pp, fill = Error)) +
  geom_col(position = position_dodge(.8), width = .7, colour = "grey15", linewidth = .2) +
  geom_text(aes(label = formatC(pp, format = "f", digits = 2)), position = position_dodge(.8), vjust = -.4, size = 3.6) +
  geom_text(data = distinct(error_suavizado_largo, Indicador, deff),
            aes(Indicador, 0, label = paste0("Efecto de diseño: ", formatC(deff, format = "f", digits = 2))),
            inherit.aes = FALSE, vjust = 1.8, size = 3.3, colour = "black") +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  scale_y_continuous(expand = expansion(mult = c(.12, .08))) +
  labs(title = "Error estándar mediano antes y después del suavizado, por indicador", x = NULL, y = "Error estándar mediano (pp)",
       caption = "Cantones-año con muestra, 2021-2025. pp = puntos porcentuales.") +
  tema_barras
guardar_png(g_error_suavizado, "12_error_original_suavizado.png", 11, 5.5, dpi = 200)

## Aporte de las variables auxiliares (acompana a la tabla_18) ----
aporte_largo <- aporte_final %>%
  transmute(Indicador = factor(unname(nombre_indicador[Indicador]), levels = rev(orden_ind)),
            Variable = unname(nombre_auxiliar_corto[variable]), aporte, total)
g_aporte <- ggplot(aporte_largo, aes(aporte, Indicador, fill = Variable)) +
  geom_col(width = .65, colour = "grey15", linewidth = .2) +
  geom_text(aes(label = formatC(aporte, format = "f", digits = 1), group = Variable,
                colour = texto_contraste(n_distinct(Variable))[match(Variable, sort(unique(Variable)))]),
            position = position_stack(vjust = .5), size = 3.5) +
  scale_colour_identity() +
  geom_text(data = distinct(aporte_largo, Indicador, total),
            aes(total, Indicador, label = paste0(formatC(total, format = "f", digits = 1), "%")),
            inherit.aes = FALSE, hjust = -.2, size = 3.8, fontface = "bold") +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), labels = \(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, .02))) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Aporte de las variables auxiliares, por indicador",
       x = "Diferencias entre cantones que explica cada variable (%)", y = NULL,
       caption = "La cifra al final de cada barra es el total que explica el modelo.") +
  tema_barras + theme(panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_aporte, "13_aporte_variables.png", 11, 5.5, dpi = 200)

## Criterio de informacion de Akaike (acompana a la tabla 5 de resultados_fay_herriot.xlsx) ----
aic <- leer_tabla_resultados(5) %>%
  transmute(Indicador = factor(unname(nombre_indicador[Indicador]), levels = orden_ind),
            sin = as.numeric(`AIC sin auxiliares`), con = as.numeric(`AIC con seleccionadas`),
            diferencia = as.numeric(`Diferencia AIC (con − sin)`)) %>%
  arrange(Indicador)
stopifnot(nrow(aic) == 5, !anyNA(aic$diferencia), !anyNA(aic$Indicador))
print(aic)
g_aic <- ggplot(aic, aes(Indicador, diferencia, fill = Indicador)) +
  geom_col(width = .6, colour = "grey15", linewidth = .2, show.legend = FALSE) +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  geom_hline(yintercept = 0, colour = "grey20") +
  geom_text(aes(label = formatC(diferencia, format = "f", digits = 1)), vjust = 1.4, size = 3.8) +
  scale_y_continuous(expand = expansion(mult = c(.1, .05))) +
  labs(title = "Diferencia del AIC al incluir las variables auxiliares, por indicador", x = NULL,
       y = "AIC con variables − AIC sin variables",
       caption = "Un valor negativo indica que el modelo con variables auxiliares ajusta mejor; solo se comparan modelos del mismo indicador.") +
  tema_barras
guardar_png(g_aic, "14_aic_diferencia.png", 11, 5.5, dpi = 200)

## Diferencia del AIC en tarjetas (otra presentacion de la misma informacion de 14_aic_diferencia.png) ----
# Una tarjeta por indicador, con el mismo estilo de las tarjetas de personas y vivienda: recuadro gris claro, franja de color a la izquierda,
# la diferencia del AIC en grande y, debajo, el AIC del modelo sin variables auxiliares y el del modelo con las variables seleccionadas.
# Cada indicador conserva el color que tiene en el grafico de barras (paleta excel_Violet).
colores_aic <- setNames(as.character(paletteer::paletteer_d("ggthemes::excel_Violet"))[seq_len(nlevels(aic$Indicador))], levels(aic$Indicador))
tarjetas_aic <- aic %>%
  mutate(titulo = toupper(as.character(Indicador)),
         texto = formatC(diferencia, format = "f", digits = 1),
         detalle = paste0("AIC sin variables: ", formatC(sin, format = "f", digits = 1),
                          "\nAIC con variables: ", formatC(con, format = "f", digits = 1)))
g_aic_tarjetas <- ggplot(tarjetas_aic) +
  geom_rect(aes(xmin = -1, xmax = -.95, ymin = 0, ymax = 1, fill = Indicador), show.legend = FALSE) +
  geom_text(aes(0, .82, label = str_wrap(titulo, 16)), family = "sans", fontface = "bold", size = 3.2, colour = "black", lineheight = .9) +
  geom_text(aes(0, .5, label = texto, colour = Indicador), family = "sans", fontface = "bold", size = 9, show.legend = FALSE) +
  geom_text(aes(0, .17, label = detalle), family = "sans", size = 2.8, colour = "black", lineheight = 1) +
  scale_fill_manual(values = colores_aic) + scale_colour_manual(values = colores_aic) +
  facet_wrap(~ Indicador, nrow = 1) +
  coord_cartesian(xlim = c(-1, 1), ylim = c(0, 1), expand = FALSE) +
  labs(caption = "Diferencia = AIC del modelo con variables auxiliares − AIC del modelo sin ellas. Un valor negativo indica que el modelo con variables auxiliares ajusta mejor.") +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA), strip.text = element_blank(),
        panel.background = element_rect(fill = "#F6F6F8", colour = "grey80", linewidth = .6),
        panel.spacing = unit(.6, "lines"), plot.margin = margin(8, 8, 8, 8),
        plot.caption = element_text(family = "sans", size = 8, hjust = 0, colour = "black", margin = margin(t = 6)))
guardar_png(g_aic_tarjetas, "14b_aic_diferencia_tarjetas.png", 12, 2.6, dpi = 200)

## Canton-anio sin dato, con dato de 0 % y con dato mayor que 0 (acompana a la tabla_13) ----
ceros_largo <- resumen_ceros_na %>%
  filter(Indicador != "TOTAL") %>%
  transmute(Indicador = factor(unname(nombre_largo_ind[Indicador]), levels = rev(orden_ind)),
            mayor = dato_mayor, cero = dato_0, na = sin_dato) %>%
  pivot_longer(-Indicador, names_to = "Grupo", values_to = "casos") %>%
  mutate(Grupo = factor(c(mayor = "Dato directo mayor que 0", cero = "Dato directo de 0%", na = "Sin dato directo")[Grupo],
                        levels = c("Dato directo mayor que 0", "Dato directo de 0%", "Sin dato directo")),
         color_texto = texto_contraste(nlevels(Grupo))[as.integer(Grupo)])
stopifnot(nrow(ceros_largo) == 15, !anyNA(ceros_largo$Indicador), !anyNA(ceros_largo$Grupo))
g_ceros <- ggplot(ceros_largo, aes(casos, Indicador, fill = Grupo)) +
  geom_col(width = .7, colour = "grey15", linewidth = .2, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(casos >= 10, casos, ""), colour = color_texto, group = Grupo),
            position = position_stack(vjust = .5, reverse = TRUE), size = 3.6, show.legend = FALSE) +
  scale_colour_identity() +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  scale_x_continuous(breaks = seq(0, 450, 50), expand = expansion(mult = c(0, .02))) +
  labs(title = "Cantones-año sin dato directo y con dato directo de 0%, por indicador", x = "Cantones-año (430 por indicador)", y = NULL,
       caption = paste("86 cantones por 5 años, 2021-2025. Pobreza por ingresos tiene 3 cantones-año con dato de 0%. Sin dato directo: el cantón-año no tiene registros encuestados para el indicador.",
                       "\nDato directo de 0%: hay muestra, pero ningún registro cumple la condición.")) +
  tema_barras + theme(panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_ceros, "15_sin_dato_y_ceros.png", 11, 5, dpi = 200)

## Modelo con todas las candidatas: valor p de cada variable (acompana a la tabla_16) ----
# Escala logaritmica del valor p; la linea marca 0.05. El color indica si el signo obtenido es el esperado.
candidatas_graf <- candidatas %>%
  mutate(Indicador = factor(unname(nombre_indicador[Indicador]), levels = orden_ind),
         variable = unname(c(nombre_auxiliar_corto, `Empleo formal` = "Empleo formal",
                             `Matrícula particular` = "Matrícula particular")[`Variable candidata`]),
         p_graf = pmax(`Valor p`, 1e-6),
         Signo = ifelse(`Signo esperado` == `Signo obtenido`, "Signo esperado", "Signo contrario al esperado"),
         etiqueta = paste0("p ", ifelse(`Valor p` < 0.001, "< 0.001", paste("=", formatC(`Valor p`, format = "f", digits = 3))),
                           "; VIF ", formatC(VIF, format = "f", digits = 2)))
stopifnot(!anyNA(candidatas_graf$Indicador), !anyNA(candidatas_graf$variable))
g_candidatas <- ggplot(candidatas_graf, aes(p_graf, reorder(variable, -p_graf))) +
  geom_vline(xintercept = 0.05, linetype = "dashed", colour = "grey30") +
  geom_segment(aes(x = 1, xend = p_graf, yend = reorder(variable, -p_graf)), colour = "grey70") +
  geom_point(aes(colour = Signo), size = 3.5) +
  geom_text(aes(label = etiqueta, hjust = ifelse(p_graf < 0.001, -0.08, 1.08)), vjust = -.9, size = 3, colour = "black") +
  facet_wrap(~ Indicador, ncol = 1, scales = "free_y") +
  scale_x_log10(breaks = c(1e-6, 1e-4, 0.001, 0.01, 0.05, 1), labels = c("< 0.000001", "0.0001", "0.001", "0.01", "0.05", "1")) +
  paletteer::scale_colour_paletteer_d("ggthemes::excel_Violet", name = NULL) +
  labs(title = "Valor p de cada variable candidata en el modelo con todas las candidatas",
       x = "Valor p (escala logarítmica)", y = NULL,
       caption = paste("La línea punteada marca 0.05: a su izquierda la variable es significativa. Valores p menores que 0.000001 se dibujan en ese valor.",
                       "\nVIF = factor de inflación de la varianza.")) +
  tema_barras + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.major.x = element_line(colour = "grey92"))
guardar_png(g_candidatas, "16_candidatas_valor_p.png", 11, 10, dpi = 200)

## Coeficientes del modelo final con su intervalo de confianza de 95 % (acompana a la tabla_17) ----
coef_ic <- leer_tabla_resultados(4) %>%
  filter(Término != "(constante)") %>%
  transmute(Indicador = factor(unname(nombre_indicador[Indicador]), levels = orden_ind),
            variable = unname(nombre_auxiliar[Término]),
            beta = as.numeric(beta), ee = as.numeric(std.error), p = as.numeric(pvalue)) %>%
  mutate(inferior = beta - 1.96 * ee, superior = beta + 1.96 * ee,
         etiqueta = paste0(formatC(beta, format = "f", digits = 2), " [", formatC(inferior, format = "f", digits = 2),
                           "; ", formatC(superior, format = "f", digits = 2), "]"))
stopifnot(nrow(coef_ic) == 9,!anyNA(coef_ic$ee), !anyNA(coef_ic$variable))
print(coef_ic)
g_coef <- ggplot(coef_ic, aes(beta, variable, colour = Indicador)) +
  geom_vline(xintercept = 0, colour = "grey30", linetype = "dashed") +
  geom_errorbarh(aes(xmin = inferior, xmax = superior), height = .25, linewidth = .7, show.legend = FALSE) +
  geom_point(size = 3.2, show.legend = FALSE) +
  paletteer::scale_colour_paletteer_d("ggthemes::excel_Violet") +
  geom_text(aes(label = etiqueta), vjust = -1.1, size = 3.2, colour = "black") +
  facet_wrap(~ Indicador, ncol = 1, scales = "free") +
  scale_y_discrete(expand = expansion(add = .8)) +
  labs(title = "Coeficientes del modelo de Fay-Herriot con su intervalo de confianza de 95%",
       x = "Coeficiente (puntos porcentuales del indicador por cada punto de la variable)", y = NULL,
       caption = paste("El punto es el coeficiente y la línea su intervalo de confianza de 95% (coeficiente ± 1.96 × error estándar).",
                       "\nSi el intervalo no toca la línea punteada (0), la variable es significativa. Cada recuadro tiene su propia escala.")) +
  tema_barras + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.major.x = element_line(colour = "grey92"))
guardar_png(g_coef, "17_coeficientes_intervalo.png", 11, 9, dpi = 200)

## Precision de las estimaciones directas (acompana a la tabla_12) ----
# Cuatro criterios en cuatro recuadros; cada barra suma los cantones-anio con muestra del indicador.
etiqueta_ee <- resumen_precision %>% filter(Indicador != "TOTAL") %>%
  transmute(Indicador, eje = paste0(unname(nombre_largo_ind[Indicador]), "\n(error mediano ", formatC(ee_mediana, format = "f", digits = 2), " pp)"))
criterios_prec <- c("Tamaño de muestra", "Grados de libertad", "Error estándar", "Coeficiente de variación")
precision_largo <- resumen_precision %>%
  filter(Indicador != "TOTAL") %>%
  left_join(etiqueta_ee, by = "Indicador") %>%
  transmute(eje = factor(eje, levels = rev(etiqueta_ee$eje[match(names(nombre_largo_ind), etiqueta_ee$Indicador)])),
            m_si = muestra_60, m_no = muestra_m60, g_si = gl_9, g_no = gl_m9,
            e_si = con_muestra - ee_cero, e_no = ee_cero,
            c_si = cv_hasta_30, c_no = cv_mayor_30, c_na = con_muestra - cv_hasta_30 - cv_mayor_30) %>%
  pivot_longer(-eje, names_to = "clave", values_to = "casos") %>%
  mutate(Criterio = factor(criterios_prec[match(substr(clave, 1, 1), c("m", "g", "e", "c"))], levels = criterios_prec),
         Resultado = factor(c(si = "Cumple", no = "No cumple", na = "No se calcula")[sub("^._", "", clave)],
                            levels = c("Cumple", "No cumple", "No se calcula")),
         color_texto = texto_contraste(nlevels(Resultado))[as.integer(Resultado)])
stopifnot(nrow(precision_largo) == 45, !anyNA(precision_largo$eje), !anyNA(precision_largo$Criterio))
g_precision <- ggplot(precision_largo, aes(casos, eje, fill = Resultado)) +
  geom_col(width = .7, colour = "grey15", linewidth = .2, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = ifelse(casos >= 25, casos, ""), colour = color_texto, group = Resultado),
            position = position_stack(vjust = .5, reverse = TRUE), size = 3.2, show.legend = FALSE) +
  scale_colour_identity() +
  facet_wrap(~ Criterio, ncol = 2) +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  scale_x_continuous(breaks = seq(0, 400, 100), expand = expansion(mult = c(0, .02))) +
  labs(title = "Precisión de las estimaciones directas por indicador", x = "Cantones-año con muestra", y = NULL,
       caption = paste("Cumple: 60 o más registros; 9 o más grados de libertad; error estándar mayor que 0; coeficiente de variación hasta 30%.",
                       "\nEl coeficiente de variación no se calcula con valor directo o error estándar de cero. pp = puntos porcentuales.")) +
  tema_barras + theme(strip.text = element_text(face = "bold", size = 12, hjust = 0),
                      panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_precision, "18_precision_estimaciones_directas.png", 12, 7.5, dpi = 200)

## Registros encuestados por indicador y anio (acompana a la tabla_9) ----
casos_graf <- casos_por_anio %>%
  mutate(Indicador = factor(unname(nombre_largo_ind[Indicador]), levels = orden_ind))
stopifnot(!anyNA(casos_graf$Indicador))
g_casos <- ggplot(casos_graf, aes(anio, casos, colour = Indicador)) +
  geom_line(linewidth = .9, show.legend = FALSE) +
  geom_point(size = 2.5, show.legend = FALSE) +
  paletteer::scale_colour_paletteer_d("ggprism::winter_bright") +
  geom_text(aes(label = format(casos, big.mark = " ")), vjust = -1, size = 3.1, colour = "black", show.legend = FALSE) +
  facet_wrap(~ Indicador, ncol = 3, scales = "free_y") +
  scale_y_continuous(labels = \(x) format(x, big.mark = " ", scientific = FALSE), expand = expansion(mult = c(.1, .2))) +
  scale_x_continuous(breaks = 2021:2025, expand = expansion(add = .4)) +
  labs(title = "Registros de la ENEMDU por indicador y año en los cantones de la Costa", x = NULL, y = "Registros encuestados",
       caption = "Registros sin factores de expansión. Cada recuadro tiene su propia escala. No se suman entre años, porque la ENEMDU repite hogares.") +
  tema_barras + theme(strip.text = element_text(face = "bold", size = 12, hjust = 0))
guardar_png(g_casos, "19_registros_por_anio.png", 12, 6.5, dpi = 200)

## Cantones con muestra por indicador y anio (acompana a la tabla_10) ----
g_cantones <- casos_graf %>%
  ggplot(aes(anio, cantones, colour = Indicador)) +
  geom_hline(yintercept = 86, linetype = "dashed", colour = "grey40") +
  geom_line(linewidth = .9, position = position_dodge(.15)) +
  geom_point(size = 2.8, position = position_dodge(.15)) +
  annotate("text", x = min(casos_graf$anio), y = 86, label = "86 cantones", vjust = -.6, hjust = 0, size = 3.3, colour = "black") +
  paletteer::scale_colour_paletteer_d("ggprism::winter_bright", name = NULL) +
  scale_y_continuous(limits = c(75, 87.5), breaks = 75:86) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Cantones con muestra por indicador y año", x = NULL, y = "Cantones con muestra (de 86)",
       caption = "Las líneas se separan un poco para que no se tapen; los indicadores que coinciden tienen el mismo número de cantones.") +
  tema_barras
guardar_png(g_cantones, "20_cantones_con_muestra.png", 11, 5.5, dpi = 200)

## Registros de la ENEMDU: que se cuenta en cada indicador (version grafica de la tabla_9) ----
# Una barra por indicador con el promedio anual de registros 2021-2025; el texto dice que se cuenta y el rango de los cinco anios.
que_se_cuenta <- casos_por_anio %>%
  group_by(Indicador) %>%
  summarise(promedio = mean(casos), inicio = casos[anio == min(anio)], fin = casos[anio == max(anio)],
            anio_ini = min(anio), anio_fin = max(anio), .groups = "drop") %>%
  mutate(nombre = unname(nombre_largo_ind[Indicador]),
         unidad = unname(unidad_indicador[Indicador]),
         eje = factor(paste0(nombre, "\n", unidad), levels = paste0(nombre, "\n", unidad)[order(promedio)]),
         rango = paste0(trimws(format(inicio, big.mark = " ")), "  vs  ", trimws(format(fin, big.mark = " "))))
stopifnot(nrow(que_se_cuenta) == 5, !anyNA(que_se_cuenta$nombre), !anyNA(que_se_cuenta$unidad))
print(que_se_cuenta)
g_que_cuenta <- ggplot(que_se_cuenta, aes(promedio, eje, fill = eje)) +
  geom_col(width = .6, show.legend = FALSE) +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  geom_text(aes(label = rango), hjust = -.05, size = 4, colour = "black") +
  scale_x_continuous(labels = \(x) format(x, big.mark = " ", scientific = FALSE),
                     expand = expansion(mult = c(0, .42))) +
  labs(title = "Qué se cuenta en cada indicador y cuántos registros tiene", x = "Registros encuestados (2021 vs 2025)", y = NULL,
       caption = paste("Registros de la ENEMDU en los 86 cantones de la Costa, sin factores de expansión. Debajo de cada indicador se indica qué se cuenta;",
                       "\nal final de la barra, el número de registros de 2021 frente al de 2025.")) +
  tema_barras + theme(axis.text.y = element_text(size = 11, lineheight = 1.1, colour = "black"),
                      panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_que_cuenta, "21_que_se_cuenta_registros.png", 11, 5.5, dpi = 200)

## Registros por canton-anio: como se reparte la muestra entre los cantones ----
# Cada punto es un canton-anio con muestra; escala logaritmica porque Guayaquil tiene miles de registros y otros cantones muy pocos.
registros_canton <- cv30 %>%
  filter(grupo != "Sin muestra", muestra_denominador > 0) %>%
  mutate(Indicador = factor(unname(nombre_largo_ind[Indicador]), levels = orden_ind))
resumen_registros_canton <- registros_canton %>%
  group_by(Indicador) %>%
  summarise(cantones_anio = n(), mediana = median(muestra_denominador), minimo = min(muestra_denominador),
            maximo = max(muestra_denominador), menos_60 = sum(muestra_denominador < marca_muestra), .groups = "drop") %>%
  mutate(pct_menos_60 = round(100 * menos_60 / cantones_anio, 1),
         eje = paste0(Indicador, "\nmediana ", round(mediana), "; menos de 60: ", menos_60, " de ", cantones_anio))
print(resumen_registros_canton)
registros_canton <- registros_canton %>%
  left_join(select(resumen_registros_canton, Indicador, eje), by = "Indicador") %>%
  mutate(eje = factor(eje, levels = rev(resumen_registros_canton$eje[match(orden_ind, resumen_registros_canton$Indicador)])))
g_reparto <- ggplot(registros_canton, aes(muestra_denominador, eje)) +
  geom_vline(xintercept = marca_muestra, linetype = "dashed", colour = color_ref) +
  geom_jitter(aes(colour = eje), height = .18, width = 0, size = 1, alpha = .6, show.legend = FALSE) +
  paletteer::scale_colour_paletteer_d("ggthemes::excel_Violet") +
  geom_boxplot(width = .5, outlier.shape = NA, fill = NA, linewidth = .6) +
  annotate("text", x = marca_muestra, y = 5.45, label = "60 registros", hjust = -.08, size = 3.4, colour = "black") +
  scale_x_log10(breaks = c(1, 10, 60, 100, 1000, 10000), labels = \(x) format(x, big.mark = " ", scientific = FALSE)) +
  labs(title = "Cómo se reparten los registros entre los cantones", x = "Registros del cantón-año (escala logarítmica)", y = NULL,
       caption = paste("Cada punto es un cantón-año con muestra, 2021-2025. La caja va del primer al tercer cuartil y la línea es la mediana.",
                       "\nLa línea punteada marca 60 registros, umbral del INEC para una estimación confiable. Junto a cada indicador: mediana de registros y cantones-año con menos de 60.")) +
  tema_barras + theme(axis.text.y = element_text(size = 11, colour = "black"),
                      panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_reparto, "22_registros_por_canton.png", 11, 6, dpi = 200)

## Error cuadratico medio antes y despues del modelo de Fay-Herriot ----
# Antes: ECM de la estimacion directa, que es igual a su varianza suavizada (psi) porque la estimacion directa es aproximadamente insesgada.
# Despues: ECM del Fay-Herriot (mseFH). Medianas de los canton-anio con muestra, en pp2; diferencia = mediana antes - mediana despues, en pp2.
ecm_indicador <- cv30 %>%
  filter(grupo != "Sin muestra") %>%
  group_by(Indicador) %>%
  summarise(antes = median(psi_d_pp2), despues = median(mse_fh_pp2),
            .groups = "drop") %>%
  mutate(diferencia = antes - despues) %>%
  mutate(Indicador = factor(unname(nombre_largo_ind[Indicador]), levels = orden_ind))
stopifnot(nrow(ecm_indicador) == 5, !anyNA(ecm_indicador$Indicador), all(ecm_indicador$despues < ecm_indicador$antes))
print(ecm_indicador)
ecm_largo <- ecm_indicador %>%
  pivot_longer(c(antes, despues), names_to = "momento", values_to = "ecm") %>%
  mutate(momento = factor(ifelse(momento == "antes", "ECM antes del modelo (estimación directa)", "ECM después del modelo (Fay-Herriot)"),
                          levels = c("ECM antes del modelo (estimación directa)", "ECM después del modelo (Fay-Herriot)")))
g_ecm <- ggplot(ecm_indicador, aes(y = Indicador)) +
  geom_segment(aes(x = antes, xend = despues, yend = Indicador), colour = "grey55", linewidth = 1,
               arrow = arrow(length = unit(.2, "cm"), type = "closed")) +
  geom_point(data = ecm_largo, aes(x = ecm, colour = momento), size = 4) +
  geom_text(aes(x = antes, label = paste0("−", formatC(diferencia, format = "f", digits = 1), " pp²")), hjust = -.3, size = 4) +
  geom_text(data = ecm_largo, aes(x = ecm, label = formatC(ecm, format = "f", digits = 1),
                                 vjust = ifelse(momento == levels(momento)[1], -1.2, 2.2)), size = 3.4, colour = "black") +
  paletteer::scale_colour_paletteer_d("ggthemes::excel_Violet", name = NULL) +
  scale_y_discrete(limits = rev(orden_ind)) +
  scale_x_continuous(expand = expansion(mult = c(.04, .22))) +
  labs(title = "Error cuadrático medio antes y después del modelo de Fay-Herriot", x = "Error cuadrático medio (pp²), mediana de los cantones-año con muestra", y = NULL,
       caption = paste("Antes: ECM de la estimación directa, igual a su varianza suavizada con el efecto de diseño, porque la estimación directa es aproximadamente insesgada.",
                       "\nDespués: ECM de la estimación de Fay-Herriot. A la derecha, disminución del ECM mediano (antes − después). pp² = puntos porcentuales al cuadrado.")) +
  tema_barras + theme(axis.text.y = element_text(size = 11, colour = "black"),
                      panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_ecm, "23_ecm_antes_despues.png", 11, 5.8, dpi = 200)

## Precision de las estimaciones directas: tamano de muestra y coeficiente de variacion (version grafica de la tabla_12) ----
# Dos recuadros; cada barra suma los cantones-anio con muestra del indicador. Datos: resumen_precision (seccion de la Tabla 12).
precision_dos <- resumen_precision %>%
  filter(Indicador != "TOTAL") %>%
  transmute(Indicador, `Muestra menor a 60` = muestra_m60, `Muestra 60 o más` = muestra_60,
            `Error estándar de cero` = ee_cero, `CV hasta 30 %` = cv_hasta_30, `CV mayor a 30 %` = cv_mayor_30,
            orden = cv_mayor_30, control = con_muestra - ee_cero - cv_hasta_30 - cv_mayor_30)
stopifnot(nrow(precision_dos) == 5, all(precision_dos$control == 0))
categorias_prec <- c("Muestra menor a 60", "Muestra 60 o más", "Error estándar de cero", "CV hasta 30 %", "CV mayor a 30 %")
precision_dos_largo <- precision_dos %>%
  pivot_longer(all_of(categorias_prec), names_to = "Categoria", values_to = "casos") %>%
  mutate(Recuadro = factor(ifelse(Categoria %in% categorias_prec[1:2], "Tamaño de muestra", "Coeficiente de variación"),
                           levels = c("Tamaño de muestra", "Coeficiente de variación")),
         Categoria = factor(Categoria, levels = categorias_prec),
         Indicador = factor(Indicador, levels = precision_dos$Indicador[order(-precision_dos$orden)]))
g_precision_dos <- ggplot(precision_dos_largo, aes(casos, Indicador, fill = Categoria)) +
  geom_col(width = .65, colour = "white", position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = casos), position = position_stack(vjust = .5, reverse = TRUE), size = 3.8, colour = "white") +
  facet_wrap(~ Recuadro) +
  paletteer::scale_fill_paletteer_d("ggthemes::excel_Violet") +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Precisión de las estimaciones directas por indicador", x = "Cantones-año con muestra (2021-2025)", y = NULL,
       caption = "Cada barra suma los cantones-año con muestra del indicador. CV = coeficiente de variación.") +
  tema_barras + theme(strip.text = element_text(face = "bold", size = 12), legend.position = "bottom",
                      panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_precision_dos, "24_precision_muestra_cv.png", 11, 5.5, dpi = 200)

## Provincias de la Costa: nombres comunes para la poblacion y las aprehensiones ----
nombre_provincia <- c("07" = "El Oro", "08" = "Esmeraldas", "09" = "Guayas", "12" = "Los Ríos",
                      "13" = "Manabí", "23" = "Santo Domingo de los Tsáchilas", "24" = "Santa Elena")

## Poblacion de 12 a 17 anios acumulada por provincia, 2021-2025 ----
# Suma de la poblacion de 12 a 17 anios de los cinco anios (proyecciones del INEC), por provincia.
poblacion_provincia <- read_excel(file.path(carpeta_excel, "01_POBLACION", "poblacion_cantonal_costa_total_12_17_2021_2025.xlsx")) %>%
  group_by(codigo = COD_PROVINCIA) %>%
  summarise(total = sum(`POBLACION 12-17`), .groups = "drop") %>%
  mutate(provincia = unname(nombre_provincia[codigo]))
stopifnot(nrow(poblacion_provincia) == 7, !anyNA(poblacion_provincia$provincia))
print(poblacion_provincia)
g_poblacion_prov <- ggplot(poblacion_provincia, aes(total, reorder(str_wrap(provincia, 18), total), fill = reorder(provincia, total))) +
  geom_col(width = .6, show.legend = FALSE) +
  geom_text(aes(label = format(total, big.mark = " ")), hjust = -.1, size = 3.8, colour = "black") +
  scale_fill_manual(values = as.character(paletteer::paletteer_d("ggthemes::excel_Violet", n = 7, type = "continuous"))) +
  scale_x_continuous(labels = \(x) format(x, big.mark = " ", scientific = FALSE), expand = expansion(mult = c(0, .15))) +
  labs(title = "Total acumulado por provincia", subtitle = "Población de 12 a 17 años, suma de los valores anuales de 2021 a 2025",
       x = "Total acumulado", y = NULL) +
  tema_barras + theme(axis.text.y = element_text(size = 11, colour = "black"),
                      panel.grid.major.x = element_line(colour = "grey92"), panel.grid.major.y = element_blank())
guardar_png(g_poblacion_prov, "25_poblacion_12_17_provincia.png", 10, 5.5, dpi = 200)

## Evolucion temporal de las aprehensiones de adolescentes por provincia, 2021-2025 ----
# Base limpia de SCRIP_DATA_APHRESIONES.R. Cada provincia tiene un color fijo.
aprehensiones_prov <- read_excel(file.path(carpeta_excel, "02_APREHENSIONES", "Data_Adolescentes_2021_2025_COSTA.xlsx")) %>%
  count(codigo = codigo_provincia, anio, name = "aprehensiones") %>%
  mutate(provincia = unname(nombre_provincia[codigo]))
stopifnot(nrow(aprehensiones_prov) == 35, !anyNA(aprehensiones_prov$provincia))
colores_provincia <- c("El Oro" = "#1F5C8B", "Esmeraldas" = "#1F7A66", "Guayas" = "#4B3F85", "Los Ríos" = "#167C84",
                       "Manabí" = "#8E3F78", "Santo Domingo de los Tsáchilas" = "#A15E21", "Santa Elena" = "#49632D")
g_aprehensiones <- ggplot(aprehensiones_prov, aes(anio, aprehensiones, colour = provincia)) +
  geom_line(linewidth = .9, show.legend = FALSE) +
  geom_point(shape = 21, fill = "white", size = 2.6, stroke = 1, show.legend = FALSE) +
  geom_text(aes(label = aprehensiones), vjust = -1, size = 3.3, fontface = "bold", show.legend = FALSE) +
  facet_wrap(~ provincia, ncol = 3, scales = "free_y", labeller = labeller(provincia = label_wrap_gen(20))) +
  scale_colour_manual(values = colores_provincia) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .25))) +
  scale_x_continuous(breaks = 2021:2025) +
  labs(title = "Evolución temporal de aprehensiones de adolescentes", subtitle = "Por provincia, 2021–2025",
       x = NULL, y = "Número de aprehensiones") +
  theme_minimal(base_family = "serif", base_size = 11) +
  theme(plot.background = element_rect(fill = "white", colour = NA), plot.title = element_text(face = "bold", size = 14),
        strip.background = element_rect(fill = "#EEF0F4", colour = "grey80"), strip.text = element_text(face = "bold", size = 11),
        panel.border = element_rect(fill = NA, colour = "grey80"), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), panel.spacing = unit(1, "lines"))
guardar_png(g_aprehensiones, "26_aprehensiones_provincia.png", 12, 7.5, dpi = 200)

## Registros de la ENEMDU de personas y vivienda: variacion 2021-2025 (tarjetas) ----
# Filas de las bases anuales de la ENEMDU (todo el pais) de 2021 y 2025.
carpeta_origen <- file.path(dirname(carpeta_excel), "DATAS_ORIGEN")
contar_filas <- function(patron) {
  f <- list.files(carpeta_origen, pattern = patron, recursive = TRUE, full.names = TRUE)
  stopifnot(length(f) == 1)
  length(readr::read_lines(f, progress = FALSE)) - 1
}
registros_enemdu <- tibble(tipo = c("REGISTROS DE PERSONAS", "REGISTROS DE VIVIENDA")) %>%
  mutate(r2021 = c(contar_filas("BDDenemdu_personas_2021_anual\\.csv$"), contar_filas("BDDenemdu_vivienda_2021_anual\\.csv$")),
         r2025 = c(contar_filas("BDDenemdu_personas_2025_anual\\.csv$"), contar_filas("BDDenemdu_vivienda_2025_anual\\.csv$")),
         variacion = 100 * (r2025 - r2021) / r2021,
         texto = paste0(ifelse(variacion > 0, "+ ", ""), formatC(variacion, format = "f", digits = 2, decimal.mark = ","), " %"),
         tipo = factor(tipo, levels = tipo), nota = "Variación acumulada 2021-2025")
print(registros_enemdu)
# Dos tarjetas juntas, cada una con recuadro gris claro y una franja del color de la variacion a la izquierda.
g_tarjetas <- ggplot(registros_enemdu) +
  geom_rect(aes(xmin = -1, xmax = -.95, ymin = 0, ymax = 1, fill = variacion > 0)) +
  geom_text(aes(0, .78, label = tipo), family = "sans", fontface = "bold", size = 3.6, colour = "black") +
  geom_text(aes(0, .48, label = texto, colour = variacion > 0), family = "sans", fontface = "bold", size = 10) +
  geom_text(aes(0, .18, label = nota), family = "sans", size = 3.2, colour = "black") +
  scale_colour_manual(values = c("TRUE" = "#2E7D32", "FALSE" = "#B71C1C"), guide = "none") +
  scale_fill_manual(values = c("TRUE" = "#2E7D32", "FALSE" = "#B71C1C"), guide = "none") +
  facet_wrap(~ tipo) +
  coord_cartesian(xlim = c(-1, 1), ylim = c(0, 1), expand = FALSE) +
  theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA), strip.text = element_blank(),
                       panel.background = element_rect(fill = "#F6F6F8", colour = "grey80", linewidth = .6),
                       panel.spacing = unit(.8, "lines"), plot.margin = margin(8, 8, 8, 8))
guardar_png(g_tarjetas, "27_tarjetas_personas_vivienda.png", 7, 1.9, dpi = 200)

## Modelo con todas las candidatas: direccion del efecto por indicador y variable (version grafica de la tabla_16) ----
# Cuadricula: indicadores arriba, variables a la izquierda. Triangulo = signo obtenido (arriba positivo, abajo negativo);
# color: coincide o no con el signo esperado; color fuerte: significativa al 5 %. Datos: objeto candidatas (Tabla 9 del Excel).
orden_variables <- c("BDH general", "BDH con componente variable", "Abandono escolar", "Matrícula particular",
                     "Empleo formal", "Salario básico", "Nacidos de madres sin pareja", "Población urbana")
flechas <- candidatas %>%
  mutate(ind = factor(str_wrap(Indicador, 16), levels = unique(str_wrap(Indicador, 16))),
         var = factor(`Variable candidata`, levels = rev(union(orden_variables, unique(`Variable candidata`)))),
         x = as.integer(ind), y = as.integer(var),
         forma = ifelse(Coeficiente > 0, 24, 25),
         Signo = factor(ifelse(`Signo esperado` == `Signo obtenido`, "Signo esperado", "Signo contrario"),
                        levels = c("Signo esperado", "Signo contrario")),
         Significancia = factor(ifelse(`Valor p` < 0.05, "Significativa", "No significativa"),
                                levels = c("Significativa", "No significativa")),
         texto_coef = formatC(Coeficiente, format = "f", digits = 3),
         texto_p = ifelse(`Valor p` < 0.001, "p <0.001", paste("p", formatC(`Valor p`, format = "f", digits = 3))))
stopifnot(!anyNA(flechas$var), !anyNA(flechas$ind))
colores_flecha <- as.character(paletteer::paletteer_d("ggthemes::excel_Violet"))[c(2, 5)]
n_ind <- nlevels(flechas$ind); n_var <- nlevels(flechas$var)
g_flechas <- ggplot(flechas) +
  geom_hline(yintercept = seq(.5, n_var + .5, 1), colour = "grey85") +
  geom_vline(xintercept = seq(.5, n_ind + .5, 1), colour = "grey85") +
  geom_point(aes(x - .17, y, shape = forma, fill = Signo, colour = Signo, alpha = Significancia), size = 6.5, stroke = .5) +
  geom_text(aes(x + .02, y + .2, label = texto_coef), hjust = 0, family = "serif", fontface = "bold", size = 3.8, colour = "black") +
  geom_text(aes(x + .02, y - .04, label = texto_p), hjust = 0, family = "serif", size = 3.3, colour = "black") +
  geom_text(aes(x + .02, y - .25, label = ifelse(is.na(VIF), "VIF -", paste("VIF", formatC(VIF, format = "f", digits = 2)))),
            hjust = 0, family = "serif", size = 3.3, colour = "black") +
  scale_shape_identity() +
  scale_fill_manual(values = colores_flecha, name = NULL) + scale_colour_manual(values = colores_flecha, name = NULL) +
  scale_alpha_manual(values = c(1, .3), name = NULL) +
  guides(fill = guide_legend(override.aes = list(shape = 24, size = 4.5)), colour = "none",
         alpha = guide_legend(override.aes = list(shape = 24, size = 4.5, fill = colores_flecha[1], colour = colores_flecha[1]))) +
  scale_x_continuous(breaks = seq_len(n_ind), labels = levels(flechas$ind), position = "top", limits = c(.5, n_ind + .5), expand = c(0, 0)) +
  scale_y_continuous(breaks = seq_len(n_var), labels = levels(flechas$var), limits = c(.5, n_var + .5), expand = c(0, 0)) +
  labs(title = "Modelo con todas las variables candidatas: dirección del efecto", x = NULL, y = NULL,
       caption = paste("▲ el indicador sube con la variable; ▼ baja. Color fuerte: significativa al 5 %; color tenue: no significativa.",
                       "\nAl lado: coeficiente (puntos porcentuales del indicador por cada punto de la variable), valor p y factor de inflación de la varianza (VIF).")) +
  theme_minimal(base_family = "serif", base_size = 12) +
  theme(plot.background = element_rect(fill = "white", colour = NA), legend.position = "bottom", panel.grid = element_blank(),
        plot.title = element_text(face = "bold", size = 14), axis.text.x.top = element_text(face = "bold", size = 11),
        axis.text.y = element_text(size = 11), plot.caption = element_text(hjust = 0, size = 9.5, lineheight = 1.3))
stopifnot(all(flechas$VIF < 5, na.rm = TRUE))
guardar_png(g_flechas, "28_candidatas_direccion_efecto.png", 11.5, 7.5, dpi = 200)

# Tabla 20. Resumen de la tabla integrada (data maestra) por canton y anio -----
# Lee Data_maestra_cantonal.xlsx (SCRIP_DATA_MAESTRA.R): los 430 canton-anio; los que no tienen registros de aprehension tienen conteo 0.
# Para cada variable: canton-anio, media, desviacion estandar, minimo, cuartiles, mediana y maximo.
variables_maestra <- c(poblacion_12_17 = "Población de 12 a 17 años", total_aprehensiones = "Aprehensiones (número)",
                       aprehensiones_por_1000_adolescentes = "Tasa de aprehensiones (por 1000)",
                       inasistencia_12_17_pct = "Inasistencia educativa (%)", desempleo_pct = "Desempleo (%)",
                       pobreza_ingresos_pct = "Pobreza por ingresos (%)",
                       nbi_adolescentes_12_17_pct = "NBI adolescente (%)",
                       monoparental_jefatura_aproximacion_pct = "Hogares monoparentales (%)")
data_maestra <- read_excel(file.path(carpeta_excel, "06_DATA_MAESTRA", "Data_maestra_cantonal.xlsx"))
stopifnot(all(names(variables_maestra) %in% names(data_maestra)), !anyNA(data_maestra[names(variables_maestra)]))
resumen_maestra <- data_maestra %>%
  pivot_longer(all_of(names(variables_maestra)), names_to = "variable", values_to = "valor") %>%
  mutate(Variable = factor(unname(variables_maestra[variable]), levels = variables_maestra)) %>%
  group_by(Variable) %>%
  summarise(n = n(), media = mean(valor), de = sd(valor), minimo = min(valor), q1 = quantile(valor, .25),
            mediana = median(valor), q3 = quantile(valor, .75), maximo = max(valor), .groups = "drop")
print(resumen_maestra)
# Poblacion y numero de aprehensiones sin decimales; tasa e indicadores con dos decimales.
numero_maestra <- function(x, v) ifelse(grepl("Población|número", v), format(round(x), big.mark = " ", trim = TRUE),
                                        formatC(x, format = "f", digits = 2))
tabla_imagen(
  resumen_maestra %>%
    transmute(Variable = as.character(Variable), `Cantones-año` = n,
              Media = numero_maestra(media, Variable), `Desviación estándar` = numero_maestra(de, Variable),
              `Mínimo` = numero_maestra(minimo, Variable), `Primer cuartil` = numero_maestra(q1, Variable),
              Mediana = numero_maestra(mediana, Variable), `Tercer cuartil` = numero_maestra(q3, Variable),
              `Máximo` = numero_maestra(maximo, Variable)),
  "Resumen de la tabla integrada por cantón y año, 2021-2025", "tabla_20_resumen_data_maestra.png", 12,
  paste("Los 430 cantones-año; sin registros de aprehensión, el conteo es 0. Indicadores estimados con el modelo de Fay-Herriot.",
        "Tasa = aprehensiones / población de 12 a 17 años × 1000."))
