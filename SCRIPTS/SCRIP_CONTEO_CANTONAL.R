# SCRIP_CONTEO_CANTONAL

# Cuenta las aprehensiones de adolescentes por cantón y año, 2021-2025, en las siete provincias de la Costa.
# Entrada: DATAS_PROCESADAS/02_APREHENSIONES/Data_Adolescentes_2021_2025_COSTA.xlsx, base limpia de SCRIP_DATA_APHRESIONES.R.
# Salida: DATAS_PROCESADAS/02_APREHENSIONES/Conteo_cantonal_2021_2025.xlsx, una fila por cantón y año con total_aprehensiones.
# Solo se cuentan los registros de tipo APREHENDIDO.
# Incluye los 86 cantones en los cinco anios (430 filas): el canton-anio sin registros de aprehension tiene total_aprehensiones = 0.
# La lista de cantones sale de DATAS_PROCESADAS/01_POBLACION (SCRIP_POBLACION_CANTONAL.R).

library(tidyverse)
library(readxl)
library(writexl)

ruta <- "C:/Users/camil/OneDrive/Desktop/TESIS/DATAS_PROCESADAS/02_APREHENSIONES/Data_Adolescentes_2021_2025_COSTA.xlsx"
ruta_poblacion <- "C:/Users/camil/OneDrive/Desktop/TESIS/DATAS_PROCESADAS/01_POBLACION/poblacion_cantonal_costa_total_12_17_2021_2025.xlsx"

datos <- read_excel(ruta)

# Lista de los 86 cantones por anio, con los nombres del archivo de poblacion.
cantones_anio <- read_excel(ruta_poblacion, sheet = "Total_adolescente") %>%
  transmute(
    anio = as.integer(`AÑO`),
    codigo_provincia = str_pad(as.character(COD_PROVINCIA), 2, pad = "0"),
    provincia = PROVINCIA,
    codigo_canton = str_pad(as.character(COD_CANTON), 4, pad = "0"),
    canton = CANTON
  )
stopifnot(nrow(cantones_anio) == 430, !anyDuplicated(cantones_anio[c("anio", "codigo_canton")]))

aprehensiones <- datos %>%
  mutate(
    anio = as.integer(anio),
    tipo = str_to_upper(str_squish(tipo)),
    codigo_provincia = str_pad(
      as.character(codigo_provincia), 2, pad = "0"
    ),
    codigo_canton = str_pad(
      as.character(codigo_canton), 4, pad = "0"
    )
  ) %>%
  filter(
    anio %in% 2021:2025,
    tipo == "APREHENDIDO",
    codigo_provincia %in% c("07", "08", "09", "12", "13", "24", "23")
  ) %>%
  count(anio, codigo_provincia, codigo_canton, name = "total_aprehensiones")

# Revision geografica: el canton pertenece a su provincia y esta en la lista de los 86 cantones.
stopifnot(
  all(substr(aprehensiones$codigo_canton, 1, 2) == aprehensiones$codigo_provincia),
  all(aprehensiones$codigo_canton %in% cantones_anio$codigo_canton)
)

# Se completan los 430 canton-anio; sin registros de aprehension, el conteo es 0.
conteo_cantonal <- cantones_anio %>%
  left_join(select(aprehensiones, -codigo_provincia), by = c("anio", "codigo_canton")) %>%
  mutate(total_aprehensiones = replace_na(total_aprehensiones, 0L)) %>%
  arrange(provincia, canton, anio)
stopifnot(sum(conteo_cantonal$total_aprehensiones) == sum(aprehensiones$total_aprehensiones))

if (interactive()) View(conteo_cantonal)

write_xlsx(
  conteo_cantonal,
  file.path(dirname(ruta), "Conteo_cantonal_2021_2025.xlsx")
)