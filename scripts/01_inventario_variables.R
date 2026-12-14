# =============================================================================
# 01_inventario_variables.R
# Inventario de variables ENAHO 2025: etiqueta, tipo, % de nulos y valores
# distintos de cada variable, calculados SOLO para Puno (ubigeo que empieza en 21).
# Proyecto: Búsqueda de hiperparámetros - Productividad agrícola en Puno
# Autora: Tania Karin Butrón Maquera
# =============================================================================

# --- 1. Paquetes ------------------------------------------------------------
paquetes <- c("haven", "dplyr", "purrr", "readr", "stringr", "tibble")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)

library(haven)
library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(tibble)

# --- 2. Rutas (CAMBIA ESTO a tu carpeta) -------------------------------------
ruta_datos     <- "c:/Users/HP/Downloads/CIENCIA_DATOS_final/datos/2025"   # carpeta que contiene las carpetas de cada módulo
carpeta_salida <- "resultados"
dir.create(carpeta_salida, showWarnings = FALSE)

archivos <- list.files(ruta_datos, pattern = "\\.sav$", recursive = TRUE,
                       full.names = TRUE, ignore.case = TRUE)
cat("Carpeta de trabajo actual:", getwd(), "\n")
cat("Archivos .sav encontrados:", length(archivos), "\n")
print(archivos)

if (length(archivos) == 0) {
  stop("No se encontró ningún .sav en '", ruta_datos, "'.\n",
       "Revisa: (1) que getwd() termine en CIENCIA_DATOS_final, ",
       "(2) que exista la carpeta datos/2025, ",
       "(3) que los .zip estén DESCOMPRIMIDOS (deben verse archivos .sav).")
}

# --- 3. Funciones de apoyo ---------------------------------------------------
# Lee un .sav; si falla por codificación, reintenta con latin1
leer_sav <- function(f) {
  tryCatch(read_sav(f),
           error = function(e) read_sav(f, encoding = "latin1"))
}

# Cuenta como nulo: NA, y en texto también las celdas vacías o con espacios
es_vacio <- function(x) {
  x <- zap_labels(x)
  if (is.character(x)) is.na(x) | str_trim(x) == "" else is.na(x)
}

# Muestra las etiquetas de valores (si las hay) o algunos valores de ejemplo
resumir_valores <- function(x, max_n = 6) {
  etiquetas <- attr(x, "labels")
  if (!is.null(etiquetas) && length(etiquetas) > 0) {
    txt <- paste0(etiquetas, "=", names(etiquetas))
  } else {
    v <- zap_labels(x)
    txt <- as.character(head(unique(v[!es_vacio(v)]), max_n + 1))
  }
  out <- paste(head(txt, max_n), collapse = " | ")
  if (length(txt) > max_n) out <- paste0(out, " | ...")
  out
}

# Inventario de un archivo
inventariar <- function(f) {
  df <- leer_sav(f)
  names(df) <- tolower(names(df))

  tiene_ubigeo <- "ubigeo" %in% names(df)
  base_puno <- if (tiene_ubigeo) {
    df[str_sub(as.character(zap_labels(df$ubigeo)), 1, 2) == "21", ]
  } else {
    df  # si no tiene ubigeo, se evalúa con todo el archivo
  }

  tibble(
    modulo           = basename(dirname(f)),
    archivo          = basename(f),
    filtrado_puno    = tiene_ubigeo,
    variable         = names(df),
    etiqueta         = map_chr(df, ~ { l <- attr(.x, "label"); if (is.null(l)) "" else as.character(l) }),
    tipo             = map_chr(df, ~ class(zap_labels(.x))[1]),
    filas_total      = nrow(df),
    filas_puno       = nrow(base_puno),
    n_nulos_puno     = map_int(base_puno, ~ sum(es_vacio(.x))),
    pct_nulos_puno   = round(100 * n_nulos_puno / pmax(filas_puno, 1), 1),
    n_distintos_puno = map_int(base_puno, ~ { v <- zap_labels(.x); n_distinct(v[!es_vacio(v)]) }),
    valores          = map_chr(base_puno, resumir_valores)
  )
}

# --- 4. Recorrer todos los archivos -----------------------------------------
inventario <- bind_rows(map(archivos, function(f) {
  cat("Leyendo:", f, "\n")
  tryCatch(inventariar(f),
           error = function(e) { message("  ERROR en ", f, ": ", conditionMessage(e)); NULL })
}))

if (nrow(inventario) == 0) {
  stop("Se encontraron archivos pero ninguno se pudo leer. Revisa los mensajes de ERROR de arriba.")
}

inventario <- inventario |>
  mutate(calidad = case_when(
    pct_nulos_puno == 0   ~ "1_completa",
    pct_nulos_puno <= 10  ~ "2_pocos_nulos_imputable",
    pct_nulos_puno <= 50  ~ "3_revisar",
    TRUE                  ~ "4_muchos_nulos"
  ))

# --- 5. Resumen por archivo --------------------------------------------------
resumen <- inventario |>
  group_by(modulo, archivo, filtrado_puno) |>
  summarise(
    filas_total          = first(filas_total),
    filas_puno           = first(filas_puno),
    n_variables          = n(),
    completas            = sum(calidad == "1_completa"),
    pocos_nulos          = sum(calidad == "2_pocos_nulos_imputable"),
    revisar              = sum(calidad == "3_revisar"),
    muchos_nulos         = sum(calidad == "4_muchos_nulos"),
    .groups = "drop"
  )

print(resumen, n = Inf)

# --- 6. Guardar (UTF-8 con BOM para que Excel lea bien las tildes) ----------
write_excel_csv(inventario, file.path(carpeta_salida, "inventario_variables_2025.csv"))
write_excel_csv(resumen,    file.path(carpeta_salida, "resumen_archivos_2025.csv"))

cat("\nListo. Revisa la carpeta '", carpeta_salida, "':\n",
    "  - inventario_variables_2025.csv (una fila por variable)\n",
    "  - resumen_archivos_2025.csv (una fila por archivo)\n", sep = "")