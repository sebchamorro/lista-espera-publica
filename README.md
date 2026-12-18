# Lista de Espera APS – App Shiny con anonimización NT-241

App Shiny en R para visualizar la lista de espera de interconsultas médicas
de Atención Primaria (APS) hacia el nivel secundario, publicada como
**datos abiertos anonimizados** según la
[Norma Técnica 241 de MINSAL](https://repositoriodeis.minsal.cl/ContenidoSitioWeb2020/EstandaresNormativa/Norma%20t%C3%A9cnica%20241%20de%20anonimizaci%C3%B3n%20datos%20abiertos.pdf)
("Anonimización de datos estructurados para publicación como datos abiertos
en el sector salud").

> **Este repositorio NO contiene datos reales.** Las planillas de
> `data/synthetic/` son 100 % inventadas (RUT `90.000.001-X`, nombres
> `PACIENTE FICTICIO 001`, etc.) y solo sirven para probar la app.

---

## Modelo de privacidad

```
 Computador del usuario (local)                         Internet
┌──────────────────────────────────────────┐
│ data/raw/*.xlsx   ← exportación SISMAULE │   NUNCA sale del computador
│   (RUT, nombres, diagnóstico, fechas)    │   (data/raw/ está en .gitignore)
│              │                           │
│              ▼  01_prepare_data.R (NT-241)│
│ data/processed/le_public_nt241.rds       │
│   (sin RUT/nombres/diagnóstico,          │
│    edad→grupo, fecha→mes, K ≥ 2)         │
│              │                           │
└──────────────┼───────────────────────────┘
               ▼  02_deploy_app.R
        shinyapps.io  ← solo app.R + RDS anónimo (+ logo)
```

1. **Los datos reales se quedan en tu computador.** Los Excel exportados de
   SISMAULE van en `data/raw/`, carpeta ignorada por git (`.gitignore`).
2. **Se anonimizan localmente** con `01_prepare_data.R`, siguiendo la NT-241:
   - Identificadores explícitos (RUT, nombres) **nunca se cargan**.
   - Texto libre (hipótesis diagnóstica) **se elimina**.
   - Edad → `grupo_edad` (tramos de 15 años); fecha de registro → `mes_registro`;
     fecha de citación → solo `atendida` y `dias_espera`.
   - **K-anonimidad ≥ 2** sobre los cuasi-identificadores
     `sexo, grupo_edad, establecimiento_origen, mes_registro`, recalculada
     siempre sobre la tupla tal como se publica. Solo a los registros que
     siguen con K < 2 se les aplica, en cascada:
     1. establecimiento de origen → `*`
     2. mes → trimestre
     3. sexo → `*`
     4. supresión del registro (último recurso).

     El script se detiene con error si el dataset final no cumple K ≥ 2.
3. **Solo el RDS anónimo se sube** a shinyapps.io con `02_deploy_app.R`
   (`appFiles` lista explícitamente `app.R`, el RDS y el logo).
4. **En la app**, toda combinación de filtros con menos de **5 registros**
   (`K_MIN = 5`) se bloquea, y en la serie mensual se suprimen los meses con
   N < 5.
5. **Credenciales**: el token y secret de shinyapps.io se configuran una vez
   en tu R (`rsconnect::setAccountInfo`) y nunca se escriben en el código.
   `rsconnect/` y `.Renviron` están en `.gitignore`.

---

## Contenido

| Archivo | Qué hace | Dónde corre |
|---|---|---|
| `00_generar_datos_sinteticos.R` | Genera las 3 planillas ficticias de `data/synthetic/` (semilla fija) | Local (opcional) |
| `01_prepare_data.R` | Lee `data/raw/*.xlsx`, anonimiza (NT-241) y genera `data/processed/le_public_nt241.rds` | **Solo local** |
| `app.R` | App Shiny; lee **solo** el RDS anonimizado | Local y shinyapps.io |
| `02_deploy_app.R` | Verifica el RDS y publica en shinyapps.io | Local |
| `data/synthetic/` | `cecosf.xlsx`, `cc.xlsx`, `cca.xlsx` ficticios, 100 filas c/u | — |
| `data/raw/` | Aquí van tus Excel reales (ignorados por git) | — |
| `www/logo.png` | Logo genérico de ejemplo; reemplázalo por el tuyo | — |

---

## Paso a paso

### 0. Requisitos

- [R](https://cran.r-project.org/) ≥ 4.1 y (recomendado) [RStudio](https://posit.co/download/rstudio-desktop/).
- [Git](https://git-scm.com/downloads) (o descargar el ZIP desde GitHub).
- Paquetes de R (una sola vez):

```r
install.packages(c(
  "shiny", "bslib", "dplyr", "tidyr", "lubridate", "ggplot2", "DT",
  "readxl", "janitor", "stringr", "readr",   # preparación
  "rsconnect",                               # deploy
  "openxlsx"                                 # solo para regenerar datos sintéticos
))
```

### 1. Clonar el repositorio

```bash
git clone https://github.com/sebchamorro/lista-espera-publica.git
cd lista-espera-publica
```
Luego abre `lista-espera-aps.Rproj` en RStudio (así el directorio de trabajo
queda en la raíz del proyecto, que es donde los scripts buscan `data/`).

### 2. Poner los datos en `data/raw/`

**Para probar con datos sintéticos:**

```bash
cp data/synthetic/*.xlsx data/raw/
```

(En Windows: copia los tres archivos de `data\synthetic\` a `data\raw\` con el
Explorador.)

**Con tus datos reales:** exporta desde SISMAULE las listas de espera
siguiendo el [tutorial de exportación desde SISMAULE](https://sebchamorro.github.io/reportes/tutorial-sismaule/)
y guárdalas como `data/raw/cecosf.xlsx`, `data/raw/cc.xlsx` y `data/raw/cca.xlsx`.
Esta carpeta está en `.gitignore`: git no la sube nunca. Verifícalo con
`git status`, que no debe listar esos archivos.

### 3. Anonimizar (genera el RDS)

```r
source("01_prepare_data.R")
```

Revisa el **Reporte NT-241** de la consola: `K mínimo` ≥ 2 (`✔ OK`), y los
porcentajes ofuscados y registros suprimidos en cada nivel.
Se crea `data/processed/le_public_nt241.rds` (y un CSV de control).

### 4. Probar localmente

```r
shiny::runApp()
```

### 5. Publicar en shinyapps.io

Una sola vez, con los datos de *shinyapps.io → Account → Tokens*
(escríbelo en la **consola**, no lo guardes en ningún archivo del repo):

```r
rsconnect::setAccountInfo(name = "TU_USUARIO", token = "TU_TOKEN", secret = "TU_SECRET")
```

Luego:

```r
source("02_deploy_app.R")
```

La app queda en `https://TU_USUARIO.shinyapps.io/lista-espera-aps-constitucion/`.
Solo se suben `app.R`, el RDS anonimizado y `www/logo.png`.

### 6. Actualizar los datos (recomendado: mensual)

Reemplaza los Excel de `data/raw/`, repite los pasos 3, 4 y 5.

---

## Formato esperado de los Excel (igual a la exportación SISMAULE)

- **Fila 1:** título del reporte (el script usa `read_excel(skip = 1)`).
- **Fila 2:** encabezados. Columnas usadas tras `janitor::clean_names()`:

| Encabezado en el Excel | Nombre limpio | Uso |
|---|---|---|
| `RUT`, `NOMBRES` | — | **No se cargan** |
| `FECHA REGISTRO` | `fecha_registro` | → `mes_registro`, `dias_espera` |
| `ESTABLECIMIENTO ORIGEN` | `establecimiento_origen` | QId |
| `ESTABLECIMIENTO DESTINO` | `establecimiento_destino` | Filtro |
| `ESPECIALIDAD` (`"OFTALMOLOGIA - AGENDA MEDICA"`) | `especialidad` | Solo se mantienen agendas médicas |
| `FECHA CITACI?B` | `fecha_citaci_b` | → `atendida`, `dias_espera` |
| `EDAD` | `edad` | → `grupo_edad` |
| `SEXO` | `sexo` | QId |
| `ESTRATIFICACI?G` | `estratificaci_g` | Atributo |
| `HIP?IS DIAGN?CA` | `hip_is_diagn_ca` | Texto libre → **se elimina** |
| `FALLECIDO` | `fallecido` | Se excluyen los no vacíos |

Los encabezados con `?` reproducen el encoding roto del exportador, que es lo
que hace que `clean_names()` produzca nombres como `fecha_citaci_b`. Los datos
sintéticos también incluyen nombres con encoding roto
(`HOSPITAL DE CONSTITUCIÝN`, `COSAM AYELÝN`) para ejercitar `corregir_estab()`.

## Sobre los datos sintéticos

- 3 archivos × 100 filas = 300 filas. De cada archivo, 3 son de personas
  fallecidas y 3 son agendas no médicas, que el script descarta a propósito:
  quedan **282 registros** en la app (registros de dic 2025 a nov 2026).
- Con tan pocas filas, la K-anonimidad ofuscaría casi todo. Por eso la mayoría
  de los registros se generan **en pares** que comparten sexo, tramo de edad,
  origen y mes; así el dataset cumple K ≥ 2 sin destruir la información,
  como ocurre naturalmente con miles de registros reales. Unas pocas filas
  se generan únicas a propósito para mostrar el ofuscamiento con `*`.
- El umbral `K_MIN = 5` de la app se nota mucho más que con datos reales:
  al combinar 2 o 3 filtros es fácil caer bajo 5 registros y ver el aviso de
  privacidad. Es el comportamiento esperado.
- `dias_espera` de las pendientes se calcula contra la fecha del día en que
  corres `01_prepare_data.R`, así que los KPI cambian levemente según el día.
- Para regenerarlos: `source("00_generar_datos_sinteticos.R")`.
