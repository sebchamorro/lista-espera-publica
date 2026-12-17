# ============================================================
# 01_prepare_data.R
# Lista de Espera APS Constitución – Preparación de datos
#
# Cumple Norma Técnica NT-241 MINSAL:
#   "Anonimización de datos estructurados para publicación
#    como datos abiertos en el sector salud"
#
# Ejecutar localmente antes de hacer deploy de la app.
# El output anonimizado se guarda en data/processed/.
# ============================================================

library(readxl)
library(dplyr)
library(janitor)
library(stringr)
library(tidyr)
library(readr)
library(lubridate)

# ─── Helpers ─────────────────────────────────────────────────

# Dos casos en los archivos fuente:
#   (a) Strings ya en UTF-8 válido → dejar como están
#   (b) Strings con bytes Latin-1/CP1252 embebidos (bug del exportador)
#       → iconv(from="CP1252") sobre texto ya en UTF-8 los corrompe
#       → solución: detectar cuáles son inválidos en UTF-8 y solo convertir esos
clean_text <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- NA_character_

  # sub = NA_character_: devuelve NA cuando hay bytes UTF-8 inválidos
  check_utf8 <- iconv(x, from = "UTF-8", to = "UTF-8", sub = NA_character_)
  invalidos  <- is.na(check_utf8) & !is.na(x)

  if (any(invalidos)) {
    x[invalidos] <- iconv(x[invalidos], from = "latin1", to = "UTF-8", sub = "")
  }

  trimws(str_squish(x))
}

# ─── Lectura de archivos fuente ───────────────────────────────
# NT-241 §3: Los identificadores explícitos (RUN, nombres) NO
# se cargan en ningún momento. Se excluyen aquí en el select().

leer_le <- function(path) {
  read_excel(path, skip = 1) %>%
    clean_names() %>%
    filter(is.na(fallecido)) %>%
    select(
      fecha_registro,
      establecimiento_origen,
      establecimiento_destino,
      especialidad,
      fecha_citaci_b,    # = fecha_citacion
      edad,
      sexo,
      estratificaci_g,   # = estratificacion
      hip_is_diagn_ca    # texto libre → se elimina en paso 2
      # rut y nombres: NO se cargan  ← IdE eliminados (NT-241 §3)
    ) %>%
    mutate(across(
      c(establecimiento_origen, establecimiento_destino,
        especialidad, sexo, estratificaci_g, hip_is_diagn_ca),
      clean_text
    ))
}

cat("▶ Cargando archivos fuente…\n")
cecosf <- leer_le("data/synthetic/cecosf.xlsx")
cc     <- leer_le("data/synthetic/cc.xlsx")
cca    <- leer_le("data/synthetic/cca.xlsx")

le_raw <- bind_rows(
  mutate(cecosf, fuente = "CECOSF"),
  mutate(cc,     fuente = "CC"),
  mutate(cca,    fuente = "CCA")
)
cat("   Total registros crudos:", nrow(le_raw), "\n")

# ─── Filtro: sólo agendas médicas ────────────────────────────
le_pre <- le_raw %>%
  filter(str_detect(especialidad,
                    regex("AGENDA MEDICA", ignore_case = TRUE))) %>%
  rename(
    fecha_citacion  = fecha_citaci_b,
    estratificacion = estratificaci_g
  ) %>%
  separate(especialidad,
           sep   = " - ",
           into  = c("especialidad", "agenda"),
           fill  = "right") %>%
  select(-agenda)

cat("   Tras filtro 'AGENDA MEDICA':", nrow(le_pre), "\n\n")

# ─── Corrección de nombres con encoding roto desde SISMAULE ──────
# readxl recibe bytes CP1252 del XML y los "arregla" a UTF-8 válido
# pero incorrecto (ej. ÉN → Ý, ÓN → ӎ). Como pasan la validación
# UTF-8, no pueden detectarse automáticamente.
# Solución: usar el prefijo ASCII (sin acentos) como ancla segura.
corregir_estab <- function(x) {
  dplyr::case_when(
    stringr::str_starts(toupper(x), "COSAM AYEL") ~
      "COSAM AYELÉN",
    stringr::str_starts(toupper(x), "HOSPITAL DE CONSTITU") ~
      "HOSPITAL DE CONSTITUCIÓN",
    TRUE ~ x
  )
}

le_pre <- le_pre %>%
  mutate(
    establecimiento_origen  = corregir_estab(establecimiento_origen),
    establecimiento_destino = corregir_estab(establecimiento_destino)
  )

cat("✔ Corrección de encoding aplicada a nombres de establecimientos\n\n")

# ─── Fecha de corte ──────────────────────────────────────────
fecha_corte <- as.POSIXct(Sys.Date(), tz = "UTC")

# ============================================================
# PASO 1 – Cálculo de variables derivadas
# (antes de cualquier supresión, con fechas exactas en memoria)
# ============================================================
le_s1 <- le_pre %>%
  mutate(
    fecha_registro    = as.POSIXct(fecha_registro, tz = "UTC"),
    fecha_citacion    = as.POSIXct(fecha_citacion, tz = "UTC"),
    fecha_ref         = if_else(is.na(fecha_citacion),
                                fecha_corte, fecha_citacion),
    dias_espera       = as.numeric(
      difftime(fecha_ref, fecha_registro, units = "days")),
    atendida          = !is.na(fecha_citacion)
  )

# ============================================================
# PASO 2 – NT-241 §3: Eliminación de identificadores explícitos
#   · rut / nombres   → no se cargaron (leer_le)
#   · hip_is_diagn_ca → texto libre; no se puede garantizar
#     anonimización → se elimina (NT-241 §3 párrafo 5)
# ============================================================
le_s2 <- le_s1 %>%
  select(-hip_is_diagn_ca, -fuente)

cat("✔ PASO 2: hipotesis_diagnostica eliminada (texto libre, NT-241 §3)\n")

# ============================================================
# PASO 3 – NT-241 §3: Generalización de cuasi-identificadores
#
# Variables QId identificadas:
#   sexo, edad, establecimiento_origen, establecimiento_destino,
#   especialidad, estratificacion, fecha_registro
#
# Técnicas aplicadas:
#   • edad          → grupo_edad (intervalos de 15 años)
#   • fecha_registro → mes_registro (year-month; se elimina fecha exacta)
#   • fecha_citacion → implícita en 'atendida' y 'dias_espera'
#   • resto          → limpiar vacíos, sin otras transformaciones
#     (k-anonimidad se evalúa en PASO 4)
# ============================================================
le_s3 <- le_s2 %>%
  mutate(
    # Generalización de edad (NT-241: "reducción de precisión")
    grupo_edad = case_when(
      is.na(edad)  ~ "Sin dato",
      edad <  15   ~ "0-14",
      edad <  30   ~ "15-29",
      edad <  45   ~ "30-44",
      edad <  60   ~ "45-59",
      edad <  75   ~ "60-74",
      TRUE         ~ "75+"
    ),
    # Generalización de fecha: día → mes
    mes_registro = floor_date(as.Date(fecha_registro), unit = "month"),
    # Homogeneización de categóricos
    sexo = case_when(
      is.na(sexo) | sexo == ""  ~ "Sin dato",
      TRUE                       ~ str_to_title(sexo)
    ),
    estratificacion = if_else(
      is.na(estratificacion) | estratificacion == "",
      "Sin dato", estratificacion),
    especialidad = if_else(
      is.na(especialidad) | especialidad == "",
      "Sin dato", especialidad),
    establecimiento_origen = if_else(
      is.na(establecimiento_origen) | establecimiento_origen == "",
      "Sin dato", establecimiento_origen),
    establecimiento_destino = if_else(
      is.na(establecimiento_destino) | establecimiento_destino == "",
      "Sin dato", establecimiento_destino),
    dias_espera = round(pmax(dias_espera, 0), 0)  # no negativos
  ) %>%
  # Eliminar variables originales que ya fueron generalizadas
  select(-edad, -fecha_registro, -fecha_citacion, -fecha_ref)

cat("✔ PASO 3: edad → grupo_edad | fecha → mes_registro\n")

# ============================================================
# PASO 4 – NT-241 §4: Verificación K-anonimidad ≥ 2
#          con ofuscamiento progresivo (masking) y supresión
#
# Tupla QId: (sexo, grupo_edad, establecimiento_origen, mes_registro)
# estratificacion y especialidad son ATRIBUTOS de salud, no QId.
#
# K se recalcula SIEMPRE sobre la tupla tal como se publicará.
# En cada nivel solo se modifican los registros que siguen con K < 2:
#   Nivel 1: establecimiento_origen → "*"
#   Nivel 2: mes_registro → trimestre (primer día del trimestre)
#   Nivel 3: sexo → "*"
#   Nivel 4: supresión del registro (último recurso, NT-241)
# Mover un registro con K = 1 no reduce el K de los demás grupos,
# y suprimirlo tampoco, por lo que al final K ≥ 2 queda garantizado.
# ============================================================

qid_pub <- c("sexo_pub", "grupo_edad", "origen_pub", "mes_pub")

calc_k <- function(df) {
  df %>%
    group_by(across(all_of(qid_pub))) %>%
    mutate(k = n()) %>%
    ungroup()
}

le_s4 <- le_s3 %>%
  mutate(
    origen_pub = establecimiento_origen,
    mes_pub    = mes_registro,
    sexo_pub   = sexo,
    nivel      = 0L
  ) %>%
  calc_k()

# --- Nivel 1: ofuscar establecimiento_origen
le_s4 <- le_s4 %>%
  mutate(nivel      = if_else(k < 2, 1L, nivel),
         origen_pub = if_else(k < 2, "*", origen_pub)) %>%
  calc_k()

# --- Nivel 2: generalizar mes a trimestre
le_s4 <- le_s4 %>%
  mutate(nivel   = if_else(k < 2, 2L, nivel),
         mes_pub = if_else(k < 2,
                           floor_date(mes_pub, unit = "quarter"),
                           mes_pub)) %>%
  calc_k()

# --- Nivel 3: ofuscar sexo
le_s4 <- le_s4 %>%
  mutate(nivel    = if_else(k < 2, 3L, nivel),
         sexo_pub = if_else(k < 2, "*", sexo_pub)) %>%
  calc_k()

# --- Nivel 4: suprimir registros que aún tengan K < 2
n_suprimidos <- sum(le_s4$k < 2)
le_s4 <- le_s4 %>%
  filter(k >= 2) %>%
  calc_k()

# ─── Reporte de k-anonimidad ──────────────────────────────────
rep_k <- le_s4 %>%
  summarise(
    n                   = n(),
    k_min               = min(k),
    k_med               = median(k),
    pct_ofuscado_origen = mean(origen_pub == "*") * 100,
    pct_ofuscado_mes_q  = mean(mes_pub != mes_registro) * 100,
    pct_ofuscado_sexo   = mean(sexo_pub == "*") * 100,
    k_lt2               = sum(k < 2)
  )

cat("\n══════ Reporte NT-241: K-Anonimidad ══════\n")
cat("  QId usados: sexo, grupo_edad, establecimiento_origen, mes_registro\n")
cat("  Registros publicados      :", rep_k$n, "\n")
cat("  K mínimo                  :", rep_k$k_min,
    if (rep_k$k_min >= 2) "✔ OK" else "✗ REVISAR", "\n")
cat("  K mediana                 :", rep_k$k_med, "\n")
cat("  % con origen ofuscado (*) :", round(rep_k$pct_ofuscado_origen, 1), "%\n")
cat("  % con mes → trimestre     :", round(rep_k$pct_ofuscado_mes_q,  1), "%\n")
cat("  % con sexo ofuscado (*)   :", round(rep_k$pct_ofuscado_sexo,   1), "%\n")
cat("  Registros suprimidos      :", n_suprimidos, "\n")
cat("  Registros K < 2           :", rep_k$k_lt2, "\n")
cat("══════════════════════════════════════════\n\n")

stopifnot("K-anonimidad < 2 en el dataset final" = rep_k$k_min >= 2)

# ============================================================
# PASO 5 – Dataset final para publicación
#   Solo variables necesarias (minimización de datos, NT-241 §2)
# ============================================================
# dias_espera en días exactos.
# Riesgo residual bajo: el K_MIN = 5 del app impide ver consultas
# con menos de 5 registros, lo que hace inviable la re-identificación
# por días de espera en la práctica.
le_public <- le_s4 %>%
  transmute(
    mes_registro            = mes_pub,
    establecimiento_origen  = origen_pub,
    establecimiento_destino,
    especialidad,
    grupo_edad,
    sexo                    = sexo_pub,
    estratificacion,
    atendida,
    dias_espera = round(pmax(dias_espera, 0), 0)
  )

# ============================================================
# PASO 6 – Guardar dataset anonimizado
# ============================================================
if (!dir.exists("data/processed")) dir.create("data/processed",
                                               recursive = TRUE)

saveRDS(le_public, "data/processed/le_public_nt241.rds")
write_csv(le_public, "data/processed/le_public_nt241.csv",
          na = "")

cat("✅ Dataset anonimizado guardado:\n")
cat("   Archivo  : data/processed/le_public_nt241.rds\n")
cat("   Registros:", nrow(le_public), "\n")
cat("   Variables:", ncol(le_public), "–",
    paste(names(le_public), collapse = ", "), "\n\n")

# ─── Tabla resumen de clasificación NT-241 ───────────────────
cat("╔══════════════════════════════════════════════════════╗\n")
cat("║  Clasificación NT-241 de variables                  ║\n")
cat("╠══════════════════╦═══════════════╦══════════════════╣\n")
cat("║ Variable         ║ Tipo NT-241   ║ Tratamiento      ║\n")
cat("╠══════════════════╬═══════════════╬══════════════════╣\n")
cat("║ rut              ║ IdE           ║ Eliminado        ║\n")
cat("║ nombres          ║ IdE           ║ Eliminado        ║\n")
cat("║ hip.diagnostica  ║ IdE (textlib) ║ Eliminado        ║\n")
cat("║ edad             ║ QId           ║ → grupo_edad     ║\n")
cat("║ fecha_registro   ║ QId           ║ → mes_registro   ║\n")
cat("║ fecha_citacion   ║ QId           ║ → atendida/días  ║\n")
cat("║ sexo             ║ QId           ║ Masking nivel 3  ║\n")
cat("║ estab. origen    ║ QId           ║ Masking nivel 1  ║\n")
cat("║ estab. destino   ║ QId           ║ Mantenido        ║\n")
cat("║ especialidad     ║ QId           ║ Mantenido        ║\n")
cat("║ estratificacion  ║ QId/As        ║ Mantenido        ║\n")
cat("║ dias_espera      ║ Ans           ║ Mantenido        ║\n")
cat("║ atendida         ║ Ans           ║ Mantenido        ║\n")
cat("╚══════════════════╩═══════════════╩══════════════════╝\n")
cat("\nK-Anonimidad mínima alcanzada: ", rep_k$k_min,
    " (requerido ≥ 2)\n")
