# =============================================================================
# 03_analisis_exploratorio.R  (versión 2)
# Análisis exploratorio (EDA) de la productividad agrícola en Puno, ENAHO 2022-2025
#
# Preguntas que responde, en orden:
#   A. ¿Cuántos datos hay y de qué calidad?               (E01, tablas)
#   B. ¿Cómo se comporta la variable objetivo?            (E02, E03)
#   C. ¿Cuánto venden y a dónde va la cosecha?            (E04)
#   D. ¿Dónde se produce más? Territorio                   (E05, E06)
#   E. ¿Qué siembran y con qué tecnología?                 (E07, E08)
#   F. ¿Qué factores se asocian a mayor productividad?    (E09, E10, E11, E12)
#   G. ¿Qué tan redundantes son las predictoras?           (E13)
#   H. ¿Es válido entrenar con 2022-2024 y probar en 2025? (E14)
#
# Entrada : datos_procesados/base_productores_puno_2022_2025.rds  (script 02)
# Salida  : figs/E01..E14_*.png  y  resultados/eda_*.csv
# Autora  : Tania Karin Butrón Maquera
# =============================================================================

paquetes <- c("dplyr", "tidyr", "ggplot2", "scales", "readr", "stringr", "forcats")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales)
  library(readr); library(stringr); library(forcats)
})

dir.create("figs", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)
set.seed(2026)

# --- Estilo (mismos colores que las diapositivas del curso) ------------------
TEAL <- "#1d6b72"; TEAL2 <- "#4f9a9f"; TEAL_CLARO <- "#cfe3e4"
NARANJA <- "#e0a33b"; GRIS <- "#9a9a9a"
tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", color = TEAL, size = 15),
        plot.subtitle = element_text(color = "grey30"),
        plot.caption = element_text(color = "grey45", size = 8.5, hjust = 0),
        panel.grid.minor = element_blank(),
        strip.text = element_text(face = "bold"),
        legend.position = "top")
fuente <- "Fuente: INEI - ENAHO 2022-2025. Productores agrícolas de Puno (muestra)."
guardar <- function(g, nombre, ancho = 9, alto = 5.5) {
  ggsave(file.path("figs", nombre), g, width = ancho, height = alto, dpi = 160, bg = "white")
  cat("  figura:", nombre, "\n")
}
pct_w <- function(x, w) weighted.mean(x, w, na.rm = TRUE)

# --- Datos -------------------------------------------------------------------
base <- readRDS("datos_procesados/base_productores_puno_2022_2025.rds")

provincias <- c("2101" = "Puno", "2102" = "Azángaro", "2103" = "Carabaya", "2104" = "Chucuito",
                "2105" = "El Collao", "2106" = "Huancané", "2107" = "Lampa", "2108" = "Melgar",
                "2109" = "Moho", "2110" = "San Antonio de Putina", "2111" = "San Román",
                "2112" = "Sandia", "2113" = "Yunguyo")

base <- base |>
  mutate(nombre_provincia = coalesce(unname(provincias[provincia]), provincia),
         con_riego = as.integer(pct_riego_tecnificado + pct_riego_gravedad + pct_riego_pozo > 0),
         grupo = if_else(anio <= 2024, "Entrenamiento (2022-2024)", "Prueba (2025)"))

cat("Productores:", nrow(base), "| Variables:", ncol(base), "\n\n")

# =============================================================================
# A. CANTIDAD Y CALIDAD DE LOS DATOS
# =============================================================================
# Tabla descriptiva de todas las variables numéricas
excluir_id <- c("anio", "factor_expansion", "latitud", "longitud")
desc <- base |>
  select(where(is.numeric), -any_of(excluir_id)) |>
  pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
  group_by(variable) |>
  summarise(n = sum(!is.na(valor)), pct_nulos = round(100 * mean(is.na(valor)), 1),
            media = mean(valor, na.rm = TRUE), desv_est = sd(valor, na.rm = TRUE),
            minimo = min(valor, na.rm = TRUE), p25 = quantile(valor, .25, na.rm = TRUE),
            mediana = median(valor, na.rm = TRUE), p75 = quantile(valor, .75, na.rm = TRUE),
            maximo = max(valor, na.rm = TRUE), pct_ceros = round(100 * mean(valor == 0, na.rm = TRUE), 1),
            .groups = "drop") |>
  mutate(across(where(is.double), ~ round(.x, 3)))
write_excel_csv(desc, "resultados/eda_estadisticos_descriptivos.csv")

# Resumen por año (ponderado con el factor de expansión)
resumen_anio <- base |>
  group_by(anio) |>
  summarise(productores_muestra = n(),
            productores_expandidos = round(sum(factor_expansion)),
            ha_cultivo_mediana = round(median(ha_cultivo), 2),
            productividad_mediana_S_ha = round(median(resp_productividad)),
            pct_vendido = round(100 * pct_w(resp_pct_vendido, factor_expansion), 1),
            pct_con_riego = round(100 * pct_w(con_riego, factor_expansion), 1),
            pct_fertilizantes = round(100 * pct_w(usa_fertilizantes, factor_expansion), 1),
            pct_asist_tecnica = round(100 * pct_w(recibe_asist_tecnica, factor_expansion), 1),
            .groups = "drop")
print(resumen_anio, width = Inf)
write_excel_csv(resumen_anio, "resultados/eda_resumen_por_anio.csv")

# E01. Tamaño de muestra por provincia y año
muestra <- base |> count(nombre_provincia, anio) |>
  complete(nombre_provincia, anio, fill = list(n = 0)) |>
  mutate(nombre_provincia = fct_reorder(nombre_provincia, n, sum))
g <- ggplot(muestra, aes(factor(anio), nombre_provincia, fill = n)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = n, color = n > max(n) * 0.55), size = 3.6, show.legend = FALSE) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "grey20")) +
  scale_fill_gradient(low = TEAL_CLARO, high = TEAL, name = "Productores") +
  labs(title = "E01. ¿Cuántos productores hay en la muestra?",
       subtitle = paste0(nrow(base), " productores agrícolas de Puno; todas las variables con 0% de nulos tras la limpieza"),
       x = NULL, y = NULL, caption = fuente) + tema +
  theme(panel.grid = element_blank(), legend.position = "right")
guardar(g, "E01_muestra_provincia_anio.png", 8, 6)

# =============================================================================
# B. LA VARIABLE OBJETIVO
# =============================================================================
# E02. Escala original vs logaritmo
med <- median(base$y_log_productividad)
g <- base |>
  transmute(`1. Soles por hectárea (escala original)` = resp_productividad,
            `2. log(soles por hectárea): variable objetivo` = y_log_productividad) |>
  pivot_longer(everything()) |>
  ggplot(aes(value)) +
  geom_histogram(aes(fill = name), bins = 45, color = "white", show.legend = FALSE) +
  scale_fill_manual(values = c(GRIS, TEAL)) +
  facet_wrap(~ name, scales = "free") +
  scale_x_continuous(labels = label_number(big.mark = " ")) +
  labs(title = "E02. La productividad es muy asimétrica: por eso se modela su logaritmo",
       subtitle = sprintf("Mediana: S/ %s por hectárea. Unos pocos productores tienen valores extremos.",
                          format(round(exp(med)), big.mark = " ")),
       x = NULL, y = "Productores", caption = fuente) + tema
guardar(g, "E02_distribucion_objetivo.png", 10, 4.8)

# E03. Estabilidad por año (necesaria para entrenar en 2022-2024 y probar en 2025)
med_anio <- base |> group_by(anio) |> summarise(m = median(y_log_productividad))
g <- ggplot(base, aes(factor(anio), y_log_productividad)) +
  geom_violin(fill = TEAL_CLARO, color = NA, scale = "width") +
  geom_boxplot(width = 0.18, fill = "white", color = TEAL, outlier.shape = NA) +
  geom_point(data = med_anio, aes(y = m), color = NARANJA, size = 3) +
  geom_text(data = med_anio, aes(y = m, label = sprintf("S/ %s", format(round(exp(m)), big.mark = " "))),
            nudge_x = 0.32, color = NARANJA, fontface = "bold", size = 3.5) +
  labs(title = "E03. La productividad tiene una distribución parecida cada año",
       subtitle = "Punto naranja: mediana en soles por hectárea. Si 2025 fuera muy distinto, la prueba no sería justa.",
       x = NULL, y = "log(S/ por hectárea)", caption = fuente) + tema
guardar(g, "E03_objetivo_por_anio.png", 8.5, 5)

# =============================================================================
# C. ¿CUÁNTO VENDEN?
# =============================================================================
destino <- base |>
  group_by(anio) |>
  summarise(Venta = sum(resp_valor_venta * factor_expansion),
            `Consumo del hogar` = sum(resp_valor_consumo * factor_expansion),
            Total = sum(resp_valor_total * factor_expansion), .groups = "drop") |>
  mutate(`Semilla, trueque, subproductos y otros` = Total - Venta - `Consumo del hogar`) |>
  select(-Total) |>
  pivot_longer(-anio, names_to = "destino", values_to = "valor") |>
  group_by(anio) |> mutate(pct = valor / sum(valor)) |> ungroup() |>
  mutate(destino = factor(destino, levels = c("Semilla, trueque, subproductos y otros", "Consumo del hogar", "Venta")))
write_excel_csv(destino, "resultados/eda_destino_cosecha.csv")

g <- ggplot(destino, aes(factor(anio), pct, fill = destino)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = percent(pct, 1)), position = position_stack(vjust = 0.5),
            color = "white", fontface = "bold", size = 3.8) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Venta" = TEAL, "Consumo del hogar" = NARANJA,
                               "Semilla, trueque, subproductos y otros" = GRIS)) +
  labs(title = "E04. La parte vendida de la cosecha crece cada año",
       subtitle = "% del valor de la producción agrícola, ponderado con el factor de expansión",
       x = NULL, y = NULL, fill = NULL, caption = fuente) + tema
guardar(g, "E04_destino_cosecha.png", 8.5, 5.5)

# =============================================================================
# D. TERRITORIO
# =============================================================================
# E05. Mapa de puntos con las coordenadas de la ENAHO
g <- ggplot(base |> arrange(y_log_productividad), aes(longitud, latitud)) +
  geom_point(aes(color = y_log_productividad, size = ha_cultivo), alpha = 0.75) +
  scale_color_gradient(low = TEAL_CLARO, high = TEAL, name = "log(S/ por ha)") +
  scale_size_area(max_size = 6, name = "Hectáreas", breaks = c(0.5, 2, 5)) +
  coord_quickmap() +
  labs(title = "E05. Dónde están los productores de la muestra",
       subtitle = "Cada punto es un productor (coordenadas del centro poblado). Color: productividad.",
       x = "Longitud", y = "Latitud", caption = fuente) + tema +
  theme(legend.position = "right")
guardar(g, "E05_mapa_productores.png", 8, 7)

# E06. Provincias: mediana con intervalo bootstrap del 95 %
boot_mediana <- function(x, B = 500) {
  b <- replicate(B, median(sample(x, replace = TRUE)))
  c(mediana = median(x), lo = unname(quantile(b, .025)), hi = unname(quantile(b, .975)))
}
prov <- base |>
  group_by(nombre_provincia) |>
  summarise(n = n(), r = list(boot_mediana(y_log_productividad)), .groups = "drop") |>
  unnest_wider(r) |>
  mutate(etiqueta = sprintf("%s (n=%d)", nombre_provincia, n),
         etiqueta = fct_reorder(etiqueta, mediana))
write_excel_csv(prov |> select(-etiqueta), "resultados/eda_provincias.csv")
g <- ggplot(prov, aes(mediana, etiqueta)) +
  geom_vline(xintercept = med, linetype = "dashed", color = GRIS) +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, color = TEAL2, linewidth = 1.2) +
  geom_point(color = NARANJA, size = 3.2) +
  labs(title = "E06. Productividad mediana por provincia",
       subtitle = "Punto: mediana · línea: intervalo bootstrap del 95% · discontinua: mediana de Puno",
       x = "log(S/ por hectárea)", y = NULL, caption = fuente) + tema
guardar(g, "E06_provincias.png", 8.5, 6)

# =============================================================================
# E. QUÉ SIEMBRAN Y CON QUÉ TECNOLOGÍA
# =============================================================================
cultivos <- c(cultiva_papa = "Papa", cultiva_quinua = "Quinua", cultiva_canihua = "Cañihua",
              cultiva_cebada = "Cebada", cultiva_haba = "Haba", cultiva_avena = "Avena",
              cultiva_oca = "Oca, olluco, isaño", cultiva_maiz = "Maíz")
cult <- base |>
  select(factor_expansion, y_log_productividad, all_of(names(cultivos))) |>
  pivot_longer(all_of(names(cultivos)), names_to = "var", values_to = "siembra") |>
  group_by(var) |>
  summarise(pct = pct_w(siembra, factor_expansion),
            dif = median(y_log_productividad[siembra == 1]) - median(y_log_productividad[siembra == 0]),
            .groups = "drop") |>
  mutate(cultivo = fct_reorder(unname(cultivos[var]), pct))
g <- ggplot(cult, aes(pct, cultivo)) +
  geom_col(fill = TEAL, width = 0.65) +
  geom_text(aes(label = percent(pct, 1)), hjust = -0.15, size = 3.6) +
  scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.12))) +
  labs(title = "E07. ¿Qué siembran los productores de Puno?",
       subtitle = "% de productores que cosechó cada cultivo (ponderado). Un productor siembra varios.",
       x = NULL, y = NULL, caption = fuente) + tema
guardar(g, "E07_cultivos.png", 8, 5)

practicas <- c(usa_fertilizantes = "Usa fertilizantes", usa_pesticidas = "Usa pesticidas",
               contrata_peones = "Contrata peones", usa_maquinaria = "Alquila maquinaria",
               con_riego = "Tiene riego", recibe_asist_tecnica = "Paga asistencia técnica",
               hace_subproductos = "Elabora subproductos", usa_internet = "Usa internet")
adop <- base |>
  select(anio, factor_expansion, all_of(names(practicas))) |>
  pivot_longer(all_of(names(practicas)), names_to = "var", values_to = "v") |>
  group_by(anio, var) |> summarise(pct = pct_w(v, factor_expansion), .groups = "drop") |>
  mutate(practica = unname(practicas[var]))
write_excel_csv(adop, "resultados/eda_adopcion_tecnologia.csv")
orden <- adop |> filter(anio == max(anio)) |> arrange(pct) |> pull(practica)
g <- ggplot(adop, aes(pct, factor(practica, levels = orden))) +
  geom_line(aes(group = practica), color = TEAL_CLARO, linewidth = 2.5) +
  geom_point(aes(color = factor(anio)), size = 3.2) +
  scale_color_manual(values = c(GRIS, TEAL_CLARO, TEAL2, NARANJA)[seq_along(unique(adop$anio))], name = NULL) +
  scale_x_continuous(labels = percent) +
  labs(title = "E08. Tecnología e insumos: ¿cuántos productores los usan?",
       subtitle = "% de productores por año (ponderado). La asistencia técnica es casi inexistente.",
       x = NULL, y = NULL, caption = fuente) + tema
guardar(g, "E08_adopcion_tecnologia.png", 8.5, 5.5)

# =============================================================================
# F. FACTORES ASOCIADOS A LA PRODUCTIVIDAD
# =============================================================================
# E09. Diferencia de medianas (con vs. sin) con intervalo bootstrap
binarias <- c(practicas, cultivos[c("cultiva_papa", "cultiva_quinua", "cultiva_haba", "cultiva_avena")],
              cria_animales = "Cría animales", productor_mujer = "Productora mujer",
              tiene_electricidad = "Vivienda con electricidad", piso_tierra = "Vivienda con piso de tierra")
dif_boot <- function(y, x, B = 500) {
  y1 <- y[x == 1]; y0 <- y[x == 0]
  if (length(y1) < 10 || length(y0) < 10) return(c(dif = NA, lo = NA, hi = NA, n1 = length(y1)))
  b <- replicate(B, median(sample(y1, replace = TRUE)) - median(sample(y0, replace = TRUE)))
  c(dif = median(y1) - median(y0), lo = unname(quantile(b, .025)), hi = unname(quantile(b, .975)), n1 = length(y1))
}
fac <- lapply(names(binarias), function(v) dif_boot(base$y_log_productividad, base[[v]])) |>
  do.call(what = rbind) |> as_tibble() |>
  mutate(factor = unname(binarias), signif = !(lo <= 0 & hi >= 0)) |>
  filter(!is.na(dif)) |>
  mutate(factor = fct_reorder(factor, dif))
write_excel_csv(fac, "resultados/eda_factores_diferencias.csv")
g <- ggplot(fac, aes(dif, factor)) +
  geom_vline(xintercept = 0, color = "grey40") +
  geom_errorbarh(aes(xmin = lo, xmax = hi), height = 0, linewidth = 1.1, color = TEAL2) +
  geom_point(aes(color = signif), size = 3.3) +
  scale_color_manual(values = c("TRUE" = NARANJA, "FALSE" = GRIS),
                     labels = c("TRUE" = "Diferencia clara", "FALSE" = "No concluyente"), name = NULL) +
  labs(title = "E09. ¿Qué se asocia a una mayor productividad?",
       subtitle = "Diferencia de medianas de log(S/ por ha) entre quienes SÍ y NO tienen cada característica (IC bootstrap 95%)",
       x = "Diferencia en log(S/ por ha)   (0,3 ≈ 35% más soles por hectárea)", y = NULL, caption = fuente) + tema
guardar(g, "E09_factores_asociados.png", 9.5, 6.5)

# E10. Tamaño de la chacra
g <- ggplot(base, aes(ha_cultivo, y_log_productividad)) +
  geom_point(alpha = 0.25, color = TEAL2, size = 1.4) +
  geom_smooth(method = "loess", formula = y ~ x, color = NARANJA, fill = NARANJA, alpha = 0.2, linewidth = 1.3) +
  geom_vline(xintercept = 0.05, linetype = "dashed", color = "grey40") +
  annotate("text", x = 0.05, y = max(base$y_log_productividad), label = " huertos < 0,05 ha\n se excluyen al modelar",
           hjust = 0, vjust = 1, size = 3.2, color = "grey30") +
  scale_x_log10(labels = label_number(accuracy = 0.01, decimal.mark = ",")) +
  labs(title = "E10. Las chacras pequeñas producen más soles por hectárea",
       subtitle = "Relación inversa tamaño-productividad. Parte es mecánica: las hectáreas también son el divisor.",
       x = "Hectáreas cultivadas (escala log)", y = "log(S/ por hectárea)", caption = fuente) + tema
guardar(g, "E10_tamano_productividad.png")

# E11. Altitud
g <- ggplot(base, aes(altitud, y_log_productividad)) +
  geom_point(alpha = 0.25, color = TEAL2, size = 1.4) +
  geom_smooth(method = "loess", formula = y ~ x, color = NARANJA, fill = NARANJA, alpha = 0.2, linewidth = 1.3) +
  scale_x_continuous(labels = label_number(big.mark = " ")) +
  labs(title = "E11. Altitud y productividad",
       subtitle = "Más altura implica más heladas y menos cultivos posibles",
       x = "Altitud (m s. n. m.)", y = "log(S/ por hectárea)", caption = fuente) + tema
guardar(g, "E11_altitud_productividad.png")

# E12. Correlación de Spearman de cada predictora con el objetivo
grupo_de <- function(v) case_when(
  str_detect(v, "^cultiva_|n_cultivos") ~ "Cultivos",
  str_detect(v, "ha_|parcela|pct_|titulo") ~ "Tierra y riego",
  str_detect(v, "gasto_|usa_fert|usa_pest|peones|asist|maquinaria|subproductos|cria_|permanente") ~ "Insumos y actividad",
  str_detect(v, "productor_|nivel_|lengua|miembros|usa_internet") ~ "Productor y hogar",
  TRUE ~ "Territorio y vivienda")
num_vars <- base |>
  select(where(is.numeric), -starts_with("resp_"), -any_of(c(excluir_id, "y_log_productividad", "con_riego"))) |>
  select(where(~ sd(.x, na.rm = TRUE) > 0))
cor_y <- tibble(variable = names(num_vars),
                rho = sapply(num_vars, cor, y = base$y_log_productividad, method = "spearman")) |>
  mutate(grupo = grupo_de(variable)) |>
  arrange(desc(abs(rho)))
write_excel_csv(cor_y, "resultados/eda_correlaciones_objetivo.csv")
g <- cor_y |> slice_head(n = 22) |>
  mutate(variable = fct_reorder(variable, rho)) |>
  ggplot(aes(rho, variable, fill = grupo)) +
  geom_col(width = 0.7) +
  geom_vline(xintercept = 0, color = "grey40") +
  scale_fill_manual(values = c("Cultivos" = TEAL, "Tierra y riego" = NARANJA, "Insumos y actividad" = TEAL2,
                               "Productor y hogar" = GRIS, "Territorio y vivienda" = "#b9c9cb"), name = NULL) +
  labs(title = "E12. Variables más asociadas a la productividad",
       subtitle = "Correlación de Spearman con log(S/ por ha), 22 más fuertes",
       x = "Correlación", y = NULL, caption = fuente) + tema +
  guides(fill = guide_legend(nrow = 2))
guardar(g, "E12_correlaciones_objetivo.png", 9, 7)

# =============================================================================
# G. REDUNDANCIA ENTRE PREDICTORAS
# =============================================================================
top <- cor_y |> slice_head(n = 18) |> pull(variable)
m <- cor(num_vars[, top], method = "spearman")
orden_vars <- top[hclust(as.dist(1 - abs(m)))$order]
cm <- as_tibble(m, rownames = "v1") |>
  pivot_longer(-v1, names_to = "v2", values_to = "rho") |>
  mutate(v1 = factor(v1, levels = orden_vars), v2 = factor(v2, levels = rev(orden_vars)))
g <- ggplot(cm, aes(v1, v2, fill = rho)) +
  geom_tile(color = "white") +
  geom_text(aes(label = ifelse(abs(rho) >= 0.5 & v1 != v2, sprintf("%.2f", rho), "")), size = 2.8) +
  scale_fill_gradient2(low = NARANJA, mid = "white", high = TEAL, limits = c(-1, 1), name = "rho") +
  labs(title = "E13. ¿Hay predictoras que dicen lo mismo?",
       subtitle = "Correlación de Spearman entre las 18 predictoras más relevantes; se muestran |rho| ≥ 0,5",
       x = NULL, y = NULL, caption = "Los árboles de XGBoost toleran variables correlacionadas, pero reparten la importancia entre ellas.") +
  tema + theme(axis.text.x = element_text(angle = 45, hjust = 1), panel.grid = element_blank(),
               legend.position = "right")
guardar(g, "E13_correlacion_predictoras.png", 9, 8)

# =============================================================================
# H. ¿ENTRENAMIENTO Y PRUEBA SE PARECEN?
# =============================================================================
comparar <- c("y_log_productividad", "log_ha_cultivo", "n_cultivos", "altitud",
              "productor_edad", "nivel_educativo", "gasto_semillas", "gasto_fertilizantes")
ks <- sapply(comparar, function(v) {
  suppressWarnings(ks.test(base[[v]][base$anio <= 2024], base[[v]][base$anio == 2025])$p.value)
})
ks_tab <- tibble(variable = comparar, p_valor_ks = round(ks, 3))
write_excel_csv(ks_tab, "resultados/eda_entrenamiento_vs_prueba.csv")
print(ks_tab)
g <- base |>
  select(grupo, all_of(comparar)) |>
  mutate(across(starts_with("gasto_"), log1p)) |>
  pivot_longer(-grupo) |>
  left_join(ks_tab, by = c("name" = "variable")) |>
  mutate(name = sprintf("%s  (KS p = %.2f)", name, p_valor_ks)) |>
  ggplot(aes(value, fill = grupo, color = grupo)) +
  geom_density(alpha = 0.35, linewidth = 0.7) +
  facet_wrap(~ name, scales = "free", ncol = 4) +
  scale_fill_manual(values = c(TEAL, NARANJA), name = NULL) +
  scale_color_manual(values = c(TEAL, NARANJA), name = NULL) +
  labs(title = "E14. Entrenamiento (2022-2024) vs. prueba (2025)",
       subtitle = "Distribuciones parecidas = la prueba en 2025 es justa. Gastos en log(1 + S/). KS: prueba de Kolmogorov-Smirnov.",
       x = NULL, y = "Densidad", caption = fuente) + tema +
  theme(axis.text.y = element_blank())
guardar(g, "E14_entrenamiento_vs_prueba.png", 12, 6)

# =============================================================================
# Hallazgos
# =============================================================================
cat("\n================ HALLAZGOS CLAVE ================\n")
cat(sprintf("- %d productores; mediana S/ %s por ha; mediana %.2f ha cultivadas.\n",
            nrow(base), format(round(exp(med)), big.mark = " "), median(base$ha_cultivo)))
cat(sprintf("- %% vendido: %s (por año).\n", paste(resumen_anio$pct_vendido, collapse = " -> ")))
cat(sprintf("- Huertos < 0,05 ha: %d (%.0f%%).\n", sum(base$ha_cultivo < 0.05), 100 * mean(base$ha_cultivo < 0.05)))
cat("- Factores con diferencia clara (E09):\n")
print(fac |> filter(signif) |> arrange(desc(dif)) |> select(factor, dif, lo, hi), n = Inf)
cat("- Correlaciones más fuertes (E12):\n")
print(head(cor_y, 8))
cat("\nListo: figuras E01-E14 en 'figs/' y tablas en 'resultados/'.\n")