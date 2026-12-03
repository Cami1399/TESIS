# INDICADORES PROVINCIALES 2021-2025: ESTIMACIONES DIRECTAS POR PROVINCIA

# Calcula los cinco indicadores para cada una de las siete provincias de la Costa y cada anio, con su error de muestreo y los criterios de precision del INEC.
# Estas estimaciones sirven como referencia para revisar la concordancia de las estimaciones cantonales de Fay-Herriot con su provincia (ESTIMACION_AREAS_PEQUENAS_MODELO_FH.R, seccion 6.5).
# La provincia se usa como referencia porque la ENEMDU anual es representativa para las 24 provincias del pais, mientras que el canton no es un dominio de la encuesta
# (INEC, Diseno muestral ENEMDU anual enero-diciembre 2025, p. 9).
# Los indicadores se construyen con las mismas funciones y reglas de INDICADORES_CANTONALES.R; solo cambia el dominio de estimacion, que pasa del canton a la provincia.
# El error de muestreo se calcula como lo hace el INEC para la ENEMDU: tecnica del ultimo conglomerado con linealizacion de Taylor, declarando el diseno con la UPM,
# el estrato y el factor de expansion (INEC, Diseno muestral ENEMDU anual enero-diciembre 2025, pp. 38-39).
# El intervalo de confianza del 95 % es la estimacion mas o menos t(0.975, grados de libertad) por su error estandar (INEC, 2025a, p. 13).
# Orden de ejecucion: este script corre INDICADORES_CANTONALES.R sin exportar y despues estima por provincia; luego se corre ESTIMACION_AREAS_PEQUENAS_MODELO_FH.R.

# Salida en DATAS_PROCESADAS: estimaciones_provinciales.xlsx, con dos hojas:
#   Indicadores_provinciales: una fila por provincia y anio, con los cinco porcentajes en columnas.
#   Estimadores_provinciales: una fila por indicador, provincia y anio, con el porcentaje, su precision y los criterios del INEC.


# 1. INDICADORES CONSTRUIDOS CON EL SCRIPT CANTONAL -----------------------------

# Se corre INDICADORES_CANTONALES.R sin exportar sus Excel, para obtener los microdatos de los cinco anios con los indicadores ya construidos.
# Asi las definiciones, los filtros y los denominadores son exactamente los mismos que en las estimaciones cantonales.
# El script cantonal deja disponibles, entre otros, estos objetos:
#   resultados_por_anio: por anio, las personas (personas_calculadas) y los hogares (hogares_calculados) de todo el pais con las variables de cada indicador.
#   estimadores: las estimaciones directas por canton y anio, que se usan en la seccion 4 para comprobar los resultados provinciales.
#   poblacion_cantonal: el catalogo de cantones y provincias del estudio.
exportar_tabla_original <- if (exists("exportar_tabla")) exportar_tabla else TRUE
exportar_tabla <- FALSE
source(file.path("C:/Users/camil/OneDrive/Desktop/TESIS/SCRIPTS", "INDICADORES_CANTONALES.R"), encoding = "UTF-8")
exportar_tabla <- exportar_tabla_original
stopifnot(exists("resultados_por_anio"), exists("estimadores"), exists("poblacion_cantonal"))

# Provincias del estudio: las siete provincias de la Costa, con su codigo de dos digitos.
provincias_estudio <- poblacion_cantonal %>%
  distinct(codigo_provincia, provincia) %>%
  arrange(codigo_provincia)
stopifnot(nrow(provincias_estudio) == 7, !anyDuplicated(provincias_estudio$codigo_provincia))
mostrar_etapa("1. Provincias del estudio", provincias_estudio)


# 2. ESTIMACION DIRECTA POR PROVINCIA -------------------------------------------

# Misma configuracion del diseno que en el script cantonal: un estrato con una sola UPM se trata con el ajuste del paquete survey,
# tanto en todo el diseno como dentro de cada dominio.
opciones_encuesta <- options(survey.lonely.psu = "adjust", survey.adjust.domain.lonely = TRUE)

# Estima un indicador por provincia en un anio.
#   d: personas u hogares de todo el pais con la variable del indicador (1 = cumple la condicion, 0 = no la cumple, NA = fuera del denominador).
#   valor: nombre de la variable del indicador; indicador: identificador del indicador; anio: anio de la ENEMDU.
# Se usa el diseno nacional completo y la provincia como dominio: las personas de otras provincias quedan en el dominio FUERA_AMBITO y no se eliminan,
# porque eliminarlas cambiaria la estructura del diseno y el calculo del error.
estimar_provincia <- function(d, valor, indicador, anio) {
  d$codigo_provincia <- substr(d$codigo_canton, 1, 2)
  d$dominio_provincia <- ifelse(d$codigo_provincia %in% provincias_estudio$codigo_provincia, d$codigo_provincia, "FUERA_AMBITO")
  columnas <- c("dominio_provincia", "upm", "estrato", "fexp", valor)
  r <- enemdu_survey_proportion(d[, columnas], value = valor,
                                group_vars = "dominio_provincia", survey_type = "anual", indicator_id = indicador)
  r <- as.data.frame(r[r$dominio_provincia != "FUERA_AMBITO", ])
  names(r)[names(r) == "dominio_provincia"] <- "codigo_provincia"
  stopifnot(nrow(r) == nrow(provincias_estudio))
  r$indicador <- indicador
  r$anio <- as.integer(anio)
  # Datos del diseno en cada provincia, contados en los registros validos del denominador:
  # suma de los factores de expansion, numero de UPM y numero de estratos con una sola UPM.
  r$denominador_expandido <- NA_real_
  r$upm_denominador <- NA_integer_
  r$estratos_upm_solitaria <- NA_integer_
  for (k in seq_len(nrow(r))) {
    ix <- d$codigo_provincia == r$codigo_provincia[k] & is.finite(d[[valor]]) & is.finite(d$fexp) & d$fexp > 0
    upm_por_estrato <- tapply(as.character(d$upm[ix]), as.character(d$estrato[ix]), function(x) length(unique(x)))
    r$denominador_expandido[k] <- sum(d$fexp[ix])
    r$upm_denominador[k] <- length(unique(d$upm[ix]))
    r$estratos_upm_solitaria[k] <- sum(upm_por_estrato == 1)
    # Control: la estimacion del paquete debe ser igual al cociente ponderado de los registros de la provincia.
    control <- sum(d$fexp[ix] * d[[valor]][ix]) / sum(d$fexp[ix])
    if (abs(control - r$estimate[k]) > 1e-8) stop("No coincide el cociente ponderado: ", indicador, ", provincia ", r$codigo_provincia[k], ", ", anio)
  }
  r
}

# Los cinco indicadores, con la misma variable y la misma base (personas u hogares) que en el script cantonal (seccion 5.11 de INDICADORES_CANTONALES.R).
resultados_provinciales <- anios_panel %>%
  set_names() %>%
  map(\(anio_actual) {
    p <- resultados_por_anio[[as.character(anio_actual)]]$personas_calculadas
    h <- resultados_por_anio[[as.character(anio_actual)]]$hogares_calculados
    bloques <- list(
      estimar_provincia(p, "inasistencia", "inasistencia_12_17", anio_actual),
      estimar_provincia(p, "desempleo_panel", "desempleo_general", anio_actual),
      estimar_provincia(p, "pobreza_panel", "pobreza_ingresos", anio_actual),
      estimar_provincia(p, "nbi_adolescente", "adolescentes_nbi_sobre_total_provisional", anio_actual),
      estimar_provincia(h, "mono", "monoparental_jefatura_aproximacion", anio_actual))
    resultado <- suppressWarnings(bind_rows(bloques))
    mostrar_etapa(paste("2. Estimaciones provinciales", anio_actual),
                  resultado %>% count(indicador, name = "provincias"))
    resultado
  }) %>%
  list_rbind()
options(opciones_encuesta)


# 3. ESTIMADORES PROVINCIALES Y CRITERIOS DE PRECISION DEL INEC ----------------

# Una fila por indicador, provincia y anio, con las mismas columnas que las estimaciones cantonales (estimaciones_originales.xlsx):
# porcentaje e intervalo del 95 % en escala 0-100, error estandar en puntos porcentuales y coeficiente de variacion en porcentaje (100 * error / estimacion),
# que queda indefinido si la estimacion es 0. Se agregan el efecto de diseno y el tamano de muestra efectivo que entrega el paquete.
estimadores_provinciales <- resultados_provinciales %>%
  as_tibble() %>%
  left_join(provincias_estudio, by = "codigo_provincia") %>%
  transmute(anio, codigo_provincia, provincia, indicador,
            valor_pct = 100 * estimate,
            error_estandar_pp = 100 * standard_error,
            limite_inferior_pct = 100 * ci_lower,
            limite_superior_pct = 100 * ci_upper,
            cv_pct = if_else(is.finite(estimate) & estimate != 0, 100 * standard_error / abs(estimate), NA_real_),
            efecto_diseno = if ("deff" %in% names(resultados_provinciales)) deff else NA_real_,
            muestra_efectiva = if ("effective_n" %in% names(resultados_provinciales)) effective_n else NA_real_,
            muestra_denominador = unweighted_n,
            grados_libertad = degrees_freedom,
            denominador_expandido, upm_denominador, estratos_upm_solitaria)

# Criterios de precision del INEC, los mismos que se marcan en las estimaciones cantonales (seccion 8.1 de INDICADORES_CANTONALES.R):
# denominador de 60 registros o mas, 9 grados de libertad o mas y error estandar menor o igual al maximo tolerable, con p en escala 0-1:
#   raiz_cubica(p^2) / 9 si p < 0.5;  raiz_cubica((1 - p)^2) / 9 si p >= 0.5.
# Fuente: INEC (2025a), Aproximacion metodologica para la evaluacion de la precision de la inferencia estadistica en encuestas de hogares con disenos complejos, pp. 22-23.
# Un error estandar de cero no cumple, porque indica falta de variacion en la muestra y no precision. Las marcas solo describen la calidad; no excluyen filas.
estimadores_provinciales <- estimadores_provinciales %>%
  mutate(error_maximo_tolerable_pp = 100 * pmin(valor_pct / 100, 1 - valor_pct / 100)^(2 / 3) / 9,
         cumple_muestra = muestra_denominador >= 60,
         cumple_gl = grados_libertad >= 9,
         cumple_error = error_estandar_pp > 1e-10 & error_estandar_pp <= error_maximo_tolerable_pp) %>%
  arrange(indicador, codigo_provincia, anio)
stopifnot(nrow(estimadores_provinciales) == 5 * nrow(provincias_estudio) * length(anios_panel),
          !anyDuplicated(estimadores_provinciales[c("anio", "codigo_provincia", "indicador")]),
          all(is.finite(estimadores_provinciales$valor_pct)))
mostrar_etapa("3. Criterios de precision INEC por indicador", estimadores_provinciales %>%
                group_by(indicador) %>%
                summarise(estimaciones = n(), muestra_60 = sum(cumple_muestra), gl_9 = sum(cumple_gl),
                          error_tolerable = sum(cumple_error), cumplen_los_tres = sum(cumple_muestra & cumple_gl & cumple_error),
                          cv_mediano_pct = round(median(cv_pct, na.rm = TRUE), 2)))


# 4. COMPROBACION CON LAS ESTIMACIONES CANTONALES ------------------------------

# La estimacion directa de una provincia es igual al promedio de las estimaciones directas de sus cantones ponderado por la suma de los factores de expansion
# del denominador de cada canton, porque cada estimacion cantonal es un cociente ponderado y, al juntarlas, queda el cociente ponderado de toda la provincia
# (estimador de Hajek; Molina, 2019, p. 25). Si la diferencia supera 1e-8 puntos porcentuales, el script se detiene.
agregado_cantonal <- estimadores %>%
  filter(is.finite(valor_pct), denominador_expandido > 0) %>%
  group_by(anio, codigo_provincia, indicador) %>%
  summarise(valor_agregado_pct = sum(denominador_expandido * valor_pct) / sum(denominador_expandido), .groups = "drop")
comprobacion <- estimadores_provinciales %>%
  select(anio, codigo_provincia, indicador, valor_pct) %>%
  left_join(agregado_cantonal, by = c("anio", "codigo_provincia", "indicador")) %>%
  mutate(diferencia_pp = valor_pct - valor_agregado_pct)
stopifnot(!anyNA(comprobacion$valor_agregado_pct), all(abs(comprobacion$diferencia_pp) < 1e-8))
mostrar_etapa("4. Comprobacion con las estimaciones cantonales", tibble(
  combinaciones = nrow(comprobacion), diferencia_maxima_pp = max(abs(comprobacion$diferencia_pp))))


# 5. INDICADORES PROVINCIALES EN FORMATO ANCHO ---------------------------------

# Una fila por provincia y anio, con los cinco porcentajes en columnas (los nombres de las columnas son los de construccion_indicadores_factores.xlsx).
indicadores_provinciales <- estimadores_provinciales %>%
  mutate(columna = unname(nombres_indicadores[indicador])) %>%
  select(anio, codigo_provincia, provincia, columna, valor_pct) %>%
  pivot_wider(names_from = columna, values_from = valor_pct) %>%
  select(anio, codigo_provincia, provincia, all_of(columnas_indicadores)) %>%
  arrange(codigo_provincia, anio)
stopifnot(nrow(indicadores_provinciales) == nrow(provincias_estudio) * length(anios_panel))
mostrar_etapa("5. Indicadores provinciales", indicadores_provinciales %>%
                mutate(across(all_of(columnas_indicadores), \(x) round(x, 2))))


# 6. EXPORTACION ---------------------------------------------------------------

# Los dos resultados quedan como objetos (indicadores_provinciales y estimadores_provinciales) y se guardan en un solo Excel con dos hojas.
if (isTRUE(exportar_tabla)) {
  writexl::write_xlsx(list(Indicadores_provinciales = indicadores_provinciales,
                           Estimadores_provinciales = estimadores_provinciales),
                      file.path(carpeta_salida, "estimaciones_provinciales.xlsx"))
  mostrar_etapa("Excel guardado", tibble(
    archivo = "estimaciones_provinciales.xlsx",
    hojas = c("Indicadores_provinciales", "Estimadores_provinciales"),
    filas = c(nrow(indicadores_provinciales), nrow(estimadores_provinciales))))
}
