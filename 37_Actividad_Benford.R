## Actividad 3.7
## Ley de Benford

library(dplyr)
library(readr)
library(ggplot2)

# Función para obtener el primer dígito significativo
primer_digito <- function(x) {
  x <- as.character(x)
  x <- gsub("\\D", "", x)
  x <- gsub("^0+", "", x)
  substr(x, 1, 1)
}

# Función para calcular frecuencias relativas del primer dígito
frecuencia_primer_digito <- function(columna) {
  digitos <- primer_digito(columna)
  tabla <- table(factor(digitos, levels = as.character(1:9)))
  prop <- prop.table(tabla)
  data.frame(
    digito = 1:9,
    frecuencia = as.numeric(prop)
  )
}

## POBLACIÓN POR MUNICIPIO

df_pob <- read_csv("37_Datos_municipios.csv")

frec_total   <- frecuencia_primer_digito(df_pob$POB24)
frec_hombres <- frecuencia_primer_digito(df_pob$HOMBRES)
frec_mujeres <- frecuencia_primer_digito(df_pob$MUJERES)

tabla_comparativa <- frec_total %>%
  rename(freq_total = frecuencia) %>%
  left_join(frec_hombres, by = "digito") %>%
  rename(freq_hombres = frecuencia) %>%
  left_join(frec_mujeres, by = "digito") %>%
  rename(freq_mujeres = frecuencia)

tabla_comparativa <- tabla_comparativa %>%
  mutate(across(starts_with("freq_"), ~ round(100 * ., 2)))


## INCIDENCIA ACUMULADA COVID

df <- read_csv("37_Datos_covid.csv") %>%
  mutate(date = as.Date(date)) %>%
  filter(!is.na(cumulative_deceased))

fechas_validas <- df %>%
  group_by(date) %>%
  summarise(num_regiones = n_distinct(location_key))

ultima_fecha_comun <- fechas_validas %>%
  filter(num_regiones == max(num_regiones)) %>%
  pull(date)

df_comun <- df %>%
  filter(date == ultima_fecha_comun) %>%
  select(date, location_key, cumulative_deceased) %>%
  filter(cumulative_deceased > 0)

primer_digito <- function(x) {
  x <- as.character(x)
  x <- gsub("\\D", "", x)
  x <- gsub("^0+", "", x)
  substr(x, 1, 1)
}

df_comun <- df_comun %>%
  mutate(digito = primer_digito(cumulative_deceased)) %>%
  filter(digito %in% as.character(1:9))

observado <- df_comun %>%
  count(digito) %>%
  mutate(freq = round(100 * n / sum(n), 2)) %>%
  arrange(as.numeric(digito))

print(observado)