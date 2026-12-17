# ============================================================
# 00_generar_datos_sinteticos.R
# Genera 3 planillas Excel FICTICIAS que imitan la exportación
# de lista de espera de SISMAULE (cecosf.xlsx, cc.xlsx, cca.xlsx).
#
# ⚠ NINGUNA fila corresponde a una persona real.
#   RUT, nombres, edades, fechas, diagnósticos y combinaciones
#   son inventados al azar (semilla fija → reproducible).
#
# Salida: data/synthetic/{cecosf,cc,cca}.xlsx  (100 filas c/u)
#
# Estructura imitada (la que espera 01_prepare_data.R):
#   · Fila 1: título del reporte (por eso read_excel(skip = 1))
#   · Fila 2: encabezados
#   · Fechas como celdas fecha de Excel (dd/mm/aaaa)
#   · Edad numérica
#   · Especialidad con formato "ESPECIALIDAD - AGENDA ..."
#   · Columna FALLECIDO vacía si la persona está viva
#   · Encabezados con caracteres rotos ("?") tal como llegan
#     desde el exportador, para que janitor::clean_names()
#     produzca exactamente fecha_citaci_b, estratificaci_g
#     e hip_is_diagn_ca.
#   · Algunos nombres de establecimiento con el encoding roto
#     (CONSTITUCIÝN, AYELÝN) para ejercitar corregir_estab().
# ============================================================

library(openxlsx)

set.seed(241)

N_FILAS   <- 100
MESES     <- seq(as.Date("2025-12-01"), as.Date("2026-11-01"), by = "month")
HOY       <- as.Date("2026-12-15")   # fecha de "exportación" simulada

especialidades_med <- c(
  "OFTALMOLOGIA", "TRAUMATOLOGIA", "OTORRINOLARINGOLOGIA",
  "CARDIOLOGIA", "DERMATOLOGIA", "GINECOLOGIA", "CIRUGIA GENERAL",
  "NEUROLOGIA", "UROLOGIA", "ENDOCRINOLOGIA", "GASTROENTEROLOGIA",
  "CIRUGIA VASCULAR PERIFERICA", "PSIQUIATRIA ADULTO"
)
peso_esp <- c(18, 15, 10, 9, 8, 8, 8, 6, 5, 4, 4, 3, 2)

especialidades_no_med <- c(
  "ODONTOLOGIA - AGENDA ODONTOLOGICA",
  "KINESIOLOGIA - AGENDA PROFESIONAL",
  "NUTRICION - AGENDA PROFESIONAL"
)

destinos <- c(
  "HOSPITAL DE CONSTITUCIÓN",
  "HOSPITAL DE CONSTITUCIÝN",          # encoding roto (se corrige)
  "HOSPITAL REGIONAL DE TALCA",
  "COSAM AYELÉN",
  "COSAM AYELÝN"                       # encoding roto (se corrige)
)

estratos <- c("G0 - SANO", "G1 - RIESGO LEVE", "G2 - RIESGO MODERADO",
              "G3 - RIESGO ALTO", NA)
peso_estr <- c(10, 30, 35, 20, 5)

hipotesis_ficticias <- c(
  "TEXTO DE EJEMPLO: CONTROL DE ESPECIALIDAD",
  "TEXTO DE EJEMPLO: EVALUACION SOLICITADA",
  "TEXTO DE EJEMPLO: DERIVACION POR SINTOMAS",
  "TEXTO DE EJEMPLO: SEGUIMIENTO"
)

# Grupos etarios iguales a los del script de preparación
rangos_edad <- list(c(1, 14), c(15, 29), c(30, 44), c(45, 59),
                    c(60, 74), c(75, 95))
peso_edad   <- c(8, 12, 18, 24, 24, 14)

destino_para <- function(esp) {
  if (grepl("PSIQUIATRIA", esp)) return(sample(destinos[4:5], 1, prob = c(4, 1)))
  sample(destinos[1:3], 1, prob = c(6, 1, 3))
}

fecha_en_mes <- function(mes) {
  ult <- as.numeric(format(seq(mes, by = "month", length.out = 2)[2] - 1, "%d"))
  mes + sample(0:(ult - 1), 1)
}

# Un "perfil" = combinación de cuasi-identificadores (sexo, tramo de
# edad, mes de registro). Se generan mayormente PARES de registros que
# comparten perfil para que, con solo 100 filas, el dataset cumpla
# K ≥ 2 sin tener que ofuscar casi todo (con datos reales de miles de
# filas esto ocurre de forma natural).
nuevo_perfil <- function() {
  list(
    sexo  = sample(c("MUJER", "HOMBRE"), 1, prob = c(58, 42)),
    rango = rangos_edad[[sample(seq_along(rangos_edad), 1, prob = peso_edad)]],
    mes   = sample(MESES, 1, prob = seq(0.6, 1.4, length.out = length(MESES)))
  )
}

fila_desde_perfil <- function(p, especialidad = NULL, fallecido = NA) {
  # Psiquiatría adulto no se ofrece al tramo 0-14; ginecología solo para mujeres
  pesos <- if (p$rango[1] < 15) peso_esp * (especialidades_med != "PSIQUIATRIA ADULTO") else peso_esp
  if (p$sexo == "HOMBRE") pesos <- pesos * (especialidades_med != "GINECOLOGIA")
  esp_base <- if (is.null(especialidad)) {
    paste0(sample(especialidades_med, 1, prob = pesos), " - AGENDA MEDICA")
  } else especialidad
  edad <- sample(p$rango[1]:p$rango[2], 1)
  f_reg <- fecha_en_mes(p$mes)
  # ~60 % atendidas; la cita ocurre entre 7 y 300 días después
  atendida <- runif(1) < 0.6
  f_cit <- if (atendida) f_reg + sample(7:300, 1) else NA
  if (!is.na(f_cit) && f_cit > HOY) f_cit <- NA
  data.frame(
    fecha_registro = f_reg,
    especialidad   = esp_base,
    destino        = destino_para(esp_base),
    fecha_citacion = as.Date(f_cit, origin = "1970-01-01"),
    edad           = edad,
    sexo           = p$sexo,
    estrato        = sample(estratos, 1, prob = peso_estr),
    hipotesis      = sample(hipotesis_ficticias, 1),
    fallecido      = fallecido,
    stringsAsFactors = FALSE
  )
}

# Perfiles compartidos entre archivos para las filas "únicas"
PERFILES_UNICOS <- list(
  list(sexo = "HOMBRE", rango = c(15, 29), mes = MESES[2]),
  list(sexo = "MUJER",  rango = c(75, 95), mes = MESES[7])
)

generar_archivo <- function(origenes, prefijo_rut, titulo) {
  filas <- list()
  # 46 pares (92 filas) de atención médica, personas vivas
  for (i in 1:46) {
    p <- nuevo_perfil()
    o <- sample(origenes, 1)
    for (j in 1:2) filas[[length(filas) + 1]] <- cbind(origen = o, fila_desde_perfil(p))
  }
  # 2 filas únicas en su establecimiento (K = 1 con los 4 QId).
  # Comparten sexo/edad/mes con filas de los OTROS archivos, así que
  # 01_prepare_data.R las resuelve ofuscando el origen con "*" (nivel 1)
  for (p in PERFILES_UNICOS) {
    filas[[length(filas) + 1]] <- cbind(origen = sample(origenes, 1),
                                        fila_desde_perfil(p))
  }
  # 3 filas NO médicas (las elimina el filtro "AGENDA MEDICA")
  for (i in 1:3) {
    filas[[length(filas) + 1]] <- cbind(origen = sample(origenes, 1),
      fila_desde_perfil(nuevo_perfil(), especialidad = sample(especialidades_no_med, 1)))
  }
  # 3 filas de personas fallecidas (las elimina filter(is.na(fallecido)))
  for (i in 1:3) {
    filas[[length(filas) + 1]] <- cbind(origen = sample(origenes, 1),
      fila_desde_perfil(nuevo_perfil(), fallecido = "SI"))
  }
  df <- do.call(rbind, filas)
  df <- df[sample(nrow(df)), ]
  stopifnot(nrow(df) == N_FILAS)

  n <- seq_len(N_FILAS)
  # RUT y nombres OBVIAMENTE ficticios (no pasan el dígito verificador
  # y el nombre lo declara). 01_prepare_data.R nunca los carga.
  data.frame(
    "N°"                     = n,
    "RUT"                    = sprintf("%s.%03d.%03d-X", prefijo_rut, n %/% 1000, n %% 1000),
    "NOMBRES"                = sprintf("PACIENTE FICTICIO %03d", n),
    "FECHA REGISTRO"         = df$fecha_registro,
    "ESTABLECIMIENTO ORIGEN" = df$origen,
    "ESTABLECIMIENTO DESTINO"= df$destino,
    "ESPECIALIDAD"           = df$especialidad,
    "FECHA CITACI?B"         = df$fecha_citacion,
    "EDAD"                   = df$edad,
    "SEXO"                   = df$sexo,
    "ESTRATIFICACI?G"        = df$estrato,
    "HIP?IS DIAGN?CA"        = df$hipotesis,
    "FALLECIDO"              = df$fallecido,
    check.names = FALSE, stringsAsFactors = FALSE
  ) -> out
  attr(out, "titulo") <- titulo
  out
}

escribir_xlsx <- function(df, ruta) {
  wb <- createWorkbook()
  addWorksheet(wb, "Lista de Espera")
  writeData(wb, 1, attr(df, "titulo"), startRow = 1, startCol = 1)
  addStyle(wb, 1, createStyle(textDecoration = "bold"), rows = 1, cols = 1)
  writeData(wb, 1, df, startRow = 2, startCol = 1,
            headerStyle = createStyle(textDecoration = "bold",
                                      fgFill = "#D9E1F2"))
  estilo_fecha <- createStyle(numFmt = "dd/mm/yyyy")
  for (col in c(4, 8)) {
    addStyle(wb, 1, estilo_fecha, rows = 3:(nrow(df) + 2), cols = col,
             gridExpand = TRUE)
  }
  setColWidths(wb, 1, cols = seq_along(df), widths = "auto")
  saveWorkbook(wb, ruta, overwrite = TRUE)
  cat("✔", ruta, "-", nrow(df), "filas\n")
}

dir.create("data/synthetic", recursive = TRUE, showWarnings = FALSE)

titulo <- function(x) paste0("REPORTE LISTA DE ESPERA - ", x,
                             " - DATOS SINTÉTICOS (FICTICIOS, SIN PERSONAS REALES)")

escribir_xlsx(
  generar_archivo("CENTRO COMUNITARIO DE SALUD FAMILIAR", "90", titulo("CECOSF")),
  "data/synthetic/cecosf.xlsx")
escribir_xlsx(
  generar_archivo(c("CENTRO DE SALUD FAMILIAR CONSTITUCION",
                    "POSTA DE SALUD RURAL"), "91", titulo("CC")),
  "data/synthetic/cc.xlsx")
escribir_xlsx(
  generar_archivo("CENTRO DE SALUD FAMILIAR CERRO ALTO", "92", titulo("CCA")),
  "data/synthetic/cca.xlsx")

cat("\nPara probar la app con estos datos:\n",
    "  copiar data/synthetic/*.xlsx a data/raw/ y ejecutar 01_prepare_data.R\n")
