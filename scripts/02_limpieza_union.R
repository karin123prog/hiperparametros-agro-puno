# =============================================================================
# 02_limpieza_union.R
# Une los módulos ENAHO (2022-2025) a nivel de PRODUCTOR AGRÍCOLA de Puno,
# calcula la productividad (S/ por hectárea cultivada) y guarda una sola base.
#
# Unidad de análisis: productor agrícola (conglome + vivienda + hogar + codperso)
# Variable objetivo : y_log_productividad = log(valor de la cosecha / ha cultivadas)
#
# Proyecto: Búsqueda de hiperparámetros - Productividad agrícola en Puno
# Autora: Tania Karin Butrón Maquera
# =============================================================================

# --- 1. Paquetes ------------------------------------------------------------
paquetes <- c("haven", "dplyr", "purrr", "readr", "stringr", "tidyr", "tibble")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)
suppressPackageStartupMessages({
  library(haven); library(dplyr); library(purrr); library(readr)
  library(stringr); library(tidyr); library(tibble)
})

# --- 2. Rutas ----------------------------------------------------------------
carpeta_datos  <- "c:/Users/HP/Downloads/CIENCIA_DATOS_final/datos"             # dentro: 2022/, 2023/, 2024/, 2025/
carpeta_salida <- "datos_procesados"
dir.create(carpeta_salida, showWarnings = FALSE)

anios <- list.dirs(carpeta_datos, recursive = FALSE, full.names = FALSE)
anios <- sort(anios[str_detect(anios, "^\\d{4}$")])
cat("Carpeta de trabajo:", getwd(), "\n")
cat("Años encontrados:", paste(anios, collapse = ", "), "\n\n")
if (length(anios) == 0) stop("No hay carpetas de años (2022, 2023...) dentro de '", carpeta_datos, "'.")

# --- 3. Funciones de apoyo ---------------------------------------------------
# Busca un archivo por patrón dentro de la carpeta del año (en cualquier subcarpeta)
buscar_archivo <- function(carpeta, patron, obligatorio = TRUE) {
  f <- list.files(carpeta, pattern = patron, recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  if (length(f) == 0) {
    if (obligatorio) stop("No se encontró el archivo '", patron, "' en ", carpeta)
    return(NA_character_)
  }
  if (length(f) > 1) message("  Aviso: varios archivos para '", patron, "'. Se usa: ", basename(f[1]))
  f[1]
}

leer <- function(f) {
  df <- tryCatch(read_sav(f), error = function(e) read_sav(f, encoding = "latin1"))
  names(df) <- tolower(names(df))
  df
}

num <- function(x) suppressWarnings(as.numeric(as.character(zap_labels(x))))
txt <- function(x) str_trim(as.character(zap_labels(x)))
pad <- function(x, n) str_pad(txt(x), n, pad = "0")

# Devuelve la columna como número, o NA si ese año no la tiene
col_num <- function(df, v) if (v %in% names(df)) num(df[[v]]) else rep(NA_real_, nrow(df))

# 1 si alguna fila cumple, 0 si ninguna, NA si no hay dato
alguno <- function(cond) if (all(is.na(cond))) NA_integer_ else as.integer(any(cond, na.rm = TRUE))

# Estandariza las claves y se queda solo con Puno (ubigeo 21xxxx)
preparar <- function(df) {
  df |>
    mutate(conglome = pad(conglome, 6),
           vivienda = pad(vivienda, 3),
           hogar    = pad(hogar, 2),
           across(any_of("codperso"), ~ pad(.x, 2)),
           ubigeo   = pad(ubigeo, 6)) |>
    filter(str_sub(ubigeo, 1, 2) == "21")
}

claves_h <- c("conglome", "vivienda", "hogar")              # hogar
claves_p <- c("conglome", "vivienda", "hogar", "codperso")  # productor / persona

sin_tildes <- function(x) toupper(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT"))

# --- 4. Procesar un año ------------------------------------------------------
procesar_anio <- function(anio) {
  cat("==== Año", anio, "====\n")
  dir_a <- file.path(carpeta_datos, anio)

  f100   <- buscar_archivo(dir_a, "^enaho01-\\d{4}-100\\.sav$")
  f200   <- buscar_archivo(dir_a, "^enaho01-\\d{4}-200\\.sav$")
  f300   <- buscar_archivo(dir_a, "^enaho01a-\\d{4}-300\\.sav$")
  f2000  <- buscar_archivo(dir_a, "^enaho02-\\d{4}-2000\\.sav$")
  f2000a <- buscar_archivo(dir_a, "^enaho02-\\d{4}-2000a\\.sav$")
  f2100  <- buscar_archivo(dir_a, "^enaho02-\\d{4}-2100\\.sav$")
  f2400  <- buscar_archivo(dir_a, "^enaho02-\\d{4}-2400\\.sav$", obligatorio = FALSE)
  fsum   <- buscar_archivo(dir_a, "^sumaria-\\d{4}\\.sav$")
  ftabla <- buscar_archivo(dir_a, "tabla_agropecuario\\.sav$", obligatorio = FALSE)

  # ---- 4.1 Producción agrícola (2100): una fila por cultivo -> por productor
  p2100 <- leer(f2100) |> preparar()
  cult  <- p2100 |>
    filter(num(p2100a) != 99, !is.na(p2100b), txt(p2100b) != "") |>
    mutate(codigo = num(p2100b))

  # Nombre del cultivo: tabla agropecuaria o, si no hay, la etiqueta del código
  etiqueta <- tryCatch(as.character(as_factor(cult$p2100b, levels = "labels")),
                       error = function(e) rep(NA_character_, nrow(cult)))
  nombre_tabla <- rep(NA_character_, nrow(cult))
  if (!is.na(ftabla)) {
    tabla <- leer(ftabla)
    tabla <- tibble(codigo = num(tabla$codigo), producto = str_trim(txt(tabla$producto)))
    nombre_tabla <- tabla$producto[match(cult$codigo, tabla$codigo)]
  }
  cult$nombre <- sin_tildes(coalesce(nombre_tabla, etiqueta, as.character(cult$codigo)))

  prod <- cult |>
    mutate(v_total   = coalesce(num(p21002n), 0),
           v_venta   = coalesce(num(p21002b), 0),
           v_consumo = coalesce(num(p21002f), 0),
           factor    = col_num(cult, "factora07")) |>
    group_by(across(all_of(c(claves_p, "ubigeo")))) |>
    summarise(
      resp_valor_total   = sum(v_total),
      resp_valor_venta   = sum(v_venta),
      resp_valor_consumo = sum(v_consumo),
      n_cultivos         = n_distinct(codigo),
      cultiva_papa       = alguno(str_detect(nombre, "\\bPAPA\\b")),
      cultiva_quinua     = alguno(str_detect(nombre, "QUINUA")),
      cultiva_canihua    = alguno(str_detect(nombre, "CANIHUA|CANIGUA|KANIWA")),
      cultiva_cebada     = alguno(str_detect(nombre, "CEBADA")),
      cultiva_haba       = alguno(str_detect(nombre, "\\bHABA")),
      cultiva_avena      = alguno(str_detect(nombre, "AVENA")),
      cultiva_oca        = alguno(str_detect(nombre, "\\bOCA\\b|OLLUCO|ISANO|MASHUA")),
      cultiva_maiz       = alguno(str_detect(nombre, "MAIZ")),
      factor_expansion   = first(factor),
      .groups = "drop")
  cat("  Productores con cosecha agrícola:", nrow(prod), "\n")

  # ---- 4.2 Parcelas (2000A): por productor
  parc <- leer(f2000a) |> preparar()
  parc <- parc |>
    mutate(ha        = coalesce(num(p2005b), 0),
           es_cultivo = coalesce(col_num(parc, "p2005c1"), 0) > 0 | coalesce(col_num(parc, "p2005c2"), 0) > 0,
           pastos     = coalesce(col_num(parc, "p2005c3"), 0) > 0,
           descanso   = coalesce(col_num(parc, "p2005c5"), 0) > 0 | coalesce(col_num(parc, "p2005c6"), 0) > 0,
           r_tecn     = coalesce(col_num(parc, "p2005f1"), 0) > 0,
           r_grav     = coalesce(col_num(parc, "p2005f2"), 0) > 0,
           r_secano   = coalesce(col_num(parc, "p2005f3"), 0) > 0,
           r_pozo     = coalesce(col_num(parc, "p2005f4"), 0) > 0,
           tenencia   = col_num(parc, "p2005d"),
           titulo     = col_num(parc, "p2005e")) |>
    group_by(across(all_of(claves_p))) |>
    summarise(
      n_parcelas            = n(),
      ha_total              = sum(ha),
      ha_cultivo            = sum(ha[es_cultivo]),
      tam_prom_parcela      = mean(ha),
      pct_parc_pastos       = mean(pastos),
      pct_parc_descanso     = mean(descanso),
      pct_riego_tecnificado = mean(r_tecn),
      pct_riego_gravedad    = mean(r_grav),
      pct_secano            = mean(r_secano),
      pct_riego_pozo        = mean(r_pozo),
      pct_tierra_propia     = mean(tenencia == 1, na.rm = TRUE),
      pct_alquila_o_partir  = mean(tenencia %in% c(2, 4)),
      pct_con_titulo        = mean(titulo %in% c(1, 2, 3)),   # NA cuenta como "sin título registrado"
      titulo_sin_dato       = as.integer(all(is.na(titulo))),
      .groups = "drop")

  # ---- 4.3 Actividad agropecuaria (2000): por productor
  act <- leer(f2000) |> preparar()
  act <- act |>
    mutate(a = col_num(act, "p20001a"), pec = col_num(act, "p20001b"), fo = col_num(act, "p20001c"),
           # p20001b solo vale 2 (pecuaria); si respondió la pregunta y está vacío = no cría
           respondio = !is.na(a) | !is.na(pec) | !is.na(fo),
           cria = if_else(respondio, coalesce(pec == 2, FALSE), NA),
           perm = col_num(act, "p20002"), sub = col_num(act, "p2200")) |>
    group_by(across(all_of(claves_p))) |>
    summarise(
      cria_animales        = alguno(cria),
      actividad_permanente = alguno(perm == 1),
      hace_subproductos    = alguno(sub == 1),   # chuño, moraya, etc.
      .groups = "drop")

  # ---- 4.4 Gastos agrícolas (2400): por productor
  if (!is.na(f2400)) {
    g <- leer(f2400) |> preparar()
    gas <- tibble(
      conglome = g$conglome, vivienda = g$vivienda, hogar = g$hogar, codperso = g$codperso,
      gasto_semillas      = coalesce(col_num(g, "p2400b"), 0),
      gasto_fertilizantes = coalesce(col_num(g, "p2400c"), 0),
      gasto_pesticidas    = coalesce(col_num(g, "p2400d"), 0),
      gasto_peones        = coalesce(col_num(g, "p2400e"), 0),
      gasto_agua_riego    = coalesce(col_num(g, "p2400i"), 0),
      gasto_asist_tecnica = coalesce(col_num(g, "p2400k"), 0),
      gasto_maquinaria    = coalesce(col_num(g, "p2400l"), 0),
      gasto_agricola_total= coalesce(col_num(g, "p2400m"), 0)) |>
      group_by(across(all_of(claves_p))) |>
      summarise(across(starts_with("gasto_"), sum), .groups = "drop")
  } else {
    message("  Aviso: este año no tiene el archivo de gastos 2400.")
    gas <- prod |> select(all_of(claves_p))
  }

  # ---- 4.5 Vivienda (módulo 1): solo encuestas completas o incompletas
  v <- leer(f100) |> preparar()
  v <- v[num(v$result) %in% c(1, 2), ]
  agua    <- if ("t110"  %in% names(v)) col_num(v, "t110")  else col_num(v, "p110")
  desague <- if ("t111a" %in% names(v)) col_num(v, "t111a") else col_num(v, "p111a")
  viv <- tibble(
    conglome = v$conglome, vivienda = v$vivienda, hogar = v$hogar,
    estrato             = col_num(v, "estrato"),
    altitud             = col_num(v, "altitud"),
    latitud             = col_num(v, "latitud"),
    longitud            = col_num(v, "longitud"),
    tiene_electricidad  = as.integer(col_num(v, "p1121") == 1),
    tiene_celular       = as.integer(col_num(v, "p1142") == 1),
    tiene_internet      = as.integer(col_num(v, "p1144") == 1),
    agua_red_publica    = as.integer(agua %in% c(1, 2)),
    desague_red_publica = as.integer(desague %in% c(1, 2)),
    piso_tierra         = as.integer(col_num(v, "p103") == 6)) |>
    distinct(across(all_of(claves_h)), .keep_all = TRUE)

  # ---- 4.6 Persona (módulo 2) y educación (módulo 3) del propio productor
  p2 <- leer(f200) |> preparar()
  per <- tibble(
    conglome = p2$conglome, vivienda = p2$vivienda, hogar = p2$hogar, codperso = p2$codperso,
    productor_mujer = as.integer(col_num(p2, "p207") == 2),
    productor_edad  = col_num(p2, "p208a"),
    productor_jefe  = as.integer(col_num(p2, "p203") == 1)) |>
    distinct(across(all_of(claves_p)), .keep_all = TRUE)

  p3 <- leer(f300) |> preparar()
  lengua <- col_num(p3, "p300a")
  edu <- tibble(
    conglome = p3$conglome, vivienda = p3$vivienda, hogar = p3$hogar, codperso = p3$codperso,
    lengua_materna = case_when(lengua == 1 ~ "quechua", lengua == 2 ~ "aimara",
                               lengua == 4 ~ "castellano", is.na(lengua) ~ NA_character_,
                               TRUE ~ "otra"),
    nivel_educativo = col_num(p3, "p301a"),          # 1 = sin nivel ... 11 = posgrado
    usa_internet    = as.integer(col_num(p3, "p314a") == 1)) |>
    distinct(across(all_of(claves_p)), .keep_all = TRUE)

  # ---- 4.7 Sumaria: solo tamaño del hogar (NO ingresos, gastos ni pobreza)
  s <- leer(fsum) |> preparar()
  sumar <- tibble(conglome = s$conglome, vivienda = s$vivienda, hogar = s$hogar,
                  miembros_hogar = col_num(s, "mieperho")) |>
    distinct(across(all_of(claves_h)), .keep_all = TRUE)

  # ---- 4.8 Unir todo
  base <- prod |>
    left_join(parc,  by = claves_p) |>
    left_join(act,   by = claves_p) |>
    left_join(gas,   by = claves_p) |>
    left_join(viv,   by = claves_h) |>
    left_join(per,   by = claves_p) |>
    left_join(edu,   by = claves_p) |>
    left_join(sumar, by = claves_h) |>
    mutate(anio = as.integer(anio),
           provincia = str_sub(ubigeo, 1, 4),
           id_productor = paste(anio, conglome, vivienda, hogar, codperso, sep = "_"))

  if (anyDuplicated(base$id_productor) > 0) warning("Hay productores duplicados en ", anio)
  cat("  Filas tras la unión:", nrow(base), "\n")
  base
}

# --- 5. Recorrer todos los años ----------------------------------------------
base <- bind_rows(map(anios, procesar_anio))

# --- 6. Variable objetivo y variables derivadas -----------------------------
base <- base |>
  mutate(
    resp_pct_vendido      = if_else(resp_valor_total > 0, resp_valor_venta / resp_valor_total, NA_real_),
    resp_productividad    = if_else(ha_cultivo > 0, resp_valor_total / ha_cultivo, NA_real_),
    y_log_productividad   = log(resp_productividad),
    log_ha_cultivo        = log1p(ha_cultivo),
    usa_fertilizantes     = as.integer(gasto_fertilizantes > 0),
    usa_pesticidas        = as.integer(gasto_pesticidas > 0),
    contrata_peones       = as.integer(gasto_peones > 0),
    recibe_asist_tecnica  = as.integer(gasto_asist_tecnica > 0),
    usa_maquinaria        = as.integer(gasto_maquinaria > 0)
  )

n_antes <- nrow(base)
base_modelo <- base |>
  filter(resp_valor_total > 0, ha_cultivo > 0, is.finite(y_log_productividad))
cat("\nProductores totales:", n_antes,
    "| Con cosecha valorizada y hectáreas cultivadas > 0:", nrow(base_modelo), "\n")

# Ordenar columnas: identificación, objetivo, respuesta (NO predictoras), predictoras
base_modelo <- base_modelo |>
  relocate(id_productor, anio, provincia, ubigeo, conglome, vivienda, hogar, codperso,
           factor_expansion, y_log_productividad, starts_with("resp_"))

# --- 7. Reporte de calidad ----------------------------------------------------
cat("\nProductores por año:\n")
print(count(base_modelo, anio))

nulos <- base_modelo |>
  summarise(across(everything(), ~ round(100 * mean(is.na(.x)), 1))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "pct_nulos") |>
  arrange(desc(pct_nulos))
cat("\nVariables con nulos (%):\n")
print(filter(nulos, pct_nulos > 0), n = Inf)

cat("\nProductividad (S/ por ha cultivada):\n")
print(summary(base_modelo$resp_productividad))

# --- 8. Guardar ----------------------------------------------------------------
write_excel_csv(base_modelo, file.path(carpeta_salida, "base_productores_puno_2022_2025.csv"))
saveRDS(base_modelo, file.path(carpeta_salida, "base_productores_puno_2022_2025.rds"))
write_excel_csv(nulos, file.path(carpeta_salida, "reporte_nulos.csv"))

cat("\nListo. Archivos en '", carpeta_salida, "':\n",
    "  - base_productores_puno_2022_2025.csv / .rds\n",
    "  - reporte_nulos.csv\n",
    "IMPORTANTE: las columnas 'resp_*' forman la respuesta; NO usarlas como predictoras.\n", sep = "")