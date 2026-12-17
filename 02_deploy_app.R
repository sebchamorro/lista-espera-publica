# ============================================================
# 02_deploy_app.R
# Deploya la app en shinyapps.io
#
# PASOS PREVIOS OBLIGATORIOS:
#   1. Tener cuenta en https://www.shinyapps.io
#   2. Ejecutar 01_prepare_data.R → genera data/processed/le_public_nt241.rds
#   3. Configurar credenciales de rsconnect (solo primera vez):
#        rsconnect::setAccountInfo(
#          name   = "TU_USUARIO",
#          token  = "TU_TOKEN",
#          secret = "TU_SECRET"
#        )
#      (obtener token en shinyapps.io → Account → Tokens)
# ============================================================

library(rsconnect)

# ─── Verificaciones previas ───────────────────────────────────

# 1. Dataset anonimizado NT-241
datos_ok <- file.exists("data/processed/le_public_nt241.rds")
if (!datos_ok) {
  stop(
    "❌ No existe data/processed/le_public_nt241.rds\n",
    "   Ejecuta primero: source('01_prepare_data.R')"
  )
}

# 2. Archivos requeridos por la app
archivos_app <- c(
  "app.R",
  "data/processed/le_public_nt241.rds",
  "www/logo.png"               # eliminar si no usas logo
)

faltantes <- archivos_app[!file.exists(archivos_app)]
if (length(faltantes) > 0) {
  # logo.png es opcional: avisar pero no detener
  logo_faltante <- grep("logo", faltantes, value = TRUE)
  resto <- setdiff(faltantes, logo_faltante)
  if (length(logo_faltante) > 0)
    message("⚠  www/logo.png no encontrado (app cargará sin logo)")
  if (length(resto) > 0)
    stop("❌ Archivos faltantes: ", paste(resto, collapse = ", "))
}

# ─── Verificar cuenta rsconnect configurada ───────────────────
cuentas <- rsconnect::accounts()
if (nrow(cuentas) == 0) {
  stop(
    "❌ No hay cuenta rsconnect configurada.\n",
    "   Ejecuta rsconnect::setAccountInfo(name, token, secret)\n",
    "   Datos disponibles en: https://www.shinyapps.io → Account → Tokens"
  )
}
cat("✔ Cuenta rsconnect:", cuentas$name[1], "\n\n")

# ─── Deploy ───────────────────────────────────────────────────
cat("▶ Iniciando deploy…\n")

# Incluir logo solo si existe
archivos_finales <- c("app.R", "data/processed/le_public_nt241.rds")
if (file.exists("www/logo.png"))
  archivos_finales <- c(archivos_finales, "www/logo.png")

rsconnect::deployApp(
  appDir        = ".",
  appPrimaryDoc = "app.R",
  appName       = "lista-espera-aps-constitucion",
  appTitle      = "Lista de Espera APS Constitución",
  appFiles      = archivos_finales,
  forceUpdate   = TRUE,
  launch.browser = FALSE   # cambiar a TRUE para abrir al terminar
)

cat("\n✅ Deploy completado.\n")
cat("   URL: https://", cuentas$name[1],
    ".shinyapps.io/lista-espera-aps-constitucion/\n", sep = "")
