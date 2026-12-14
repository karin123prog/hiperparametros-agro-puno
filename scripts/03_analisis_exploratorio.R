# =============================================================================
# 03_analisis_exploratorio.R
# Análisis exploratorio (EDA) de la productividad agrícola en Puno, ENAHO 2022-2025
# Entrada : datos_procesados/base_productores_puno_2022_2025.rds  (del script 02)
# Salida  : figs/*.png  y  resultados/eda_*.csv
# Autora  : Tania Karin Butrón Maquera
# =============================================================================

paquetes <- c("dplyr", "tidyr", "ggplot2", "scales", "readr", "stringr")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales); library(readr); library(stringr)
})

dir.create("figs", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)

base <- readRDS("datos_procesados/base_productores_puno_2022_2025.rds")
cat("Productores:", nrow(base), "| Variables:", ncol(base), "\n")

# Nombres de provincias de Puno (código INEI: departamento 21 + provincia)
provincias <- c("2101" = "Puno", "2102" = "Azángaro", "2103" = "Carabaya", "2104" = "Chucuito",
                "2105" = "El Collao", "2106" = "Huancané", "2107" = "Lampa", "2108" = "Melgar",
                "2109" = "Moho", "2110" = "San Antonio de Putina", "2111" = "San Román",
                "2112" = "Sandia", "2113" = "Yunguyo")

base <- base |>
  mutate(nombre_provincia = coalesce(unname(provincias[provincia]), provincia),
         tiene_riego = if_else(pct_riego_tecnificado + pct_riego_gravedad + pct_riego_pozo > 0,
                               "Con riego", "Solo secano"),
         fertiliza = if_else(usa_fertilizantes == 1, "Usa fertilizantes", "No usa"))

guardar <- function(g, nombre, ancho = 8, alto = 5) {
  ggsave(file.path("figs", nombre), g, width = ancho, height = alto, dpi = 150, bg = "white")
  cat("  figura:", nombre, "\n")
}
tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())

# --- 1. Resumen por año (ponderado con el factor de expansión) ----------------
resumen_anio <- base |>
  group_by(anio) |>
  summarise(productores_muestra = n(),
            productores_expandidos = round(sum(factor_expansion)),
            ha_cultivo_mediana = median(ha_cultivo),
            productividad_mediana_S_ha = median(resp_productividad),
            pct_vendido_promedio = round(100 * weighted.mean(resp_pct_vendido, factor_expansion), 1),
            pct_con_riego = round(100 * weighted.mean(tiene_riego == "Con riego", factor_expansion), 1),
            pct_usa_fertilizantes = round(100 * weighted.mean(usa_fertilizantes, factor_expansion), 1),
            pct_asist_tecnica = round(100 * weighted.mean(recibe_asist_tecnica, factor_expansion), 1),
            .groups = "drop")
print(resumen_anio)
write_excel_csv(resumen_anio, "resultados/eda_resumen_por_anio.csv")

# --- 2. Distribución de la productividad (original vs. logaritmo) ------------
g1 <- base |>
  select(`S/ por hectárea` = resp_productividad, `log(S/ por hectárea)` = y_log_productividad) |>
  pivot_longer(everything()) |>
  mutate(name = factor(name, levels = c("S/ por hectárea", "log(S/ por hectárea)"))) |>
  ggplot(aes(value)) +
  geom_histogram(bins = 40, fill = "#2a7f62", color = "white") +
  facet_wrap(~ name, scales = "free") +
  labs(title = "Distribución de la productividad agrícola",
       subtitle = "La escala original es muy asimétrica; por eso el modelo predice el logaritmo",
       x = NULL, y = "Productores") + tema
guardar(g1, "01_distribucion_productividad.png", 10, 4.5)

# --- 3. Destino de la cosecha: ¿cuánto venden? -------------------------------
destino <- base |>
  group_by(anio) |>
  summarise(Venta = sum(resp_valor_venta * factor_expansion),
            `Consumo del hogar` = sum(resp_valor_consumo * factor_expansion),
            Total = sum(resp_valor_total * factor_expansion), .groups = "drop") |>
  mutate(`Semilla, trueque y otros` = Total - Venta - `Consumo del hogar`) |>
  select(-Total) |>
  pivot_longer(-anio, names_to = "destino", values_to = "valor") |>
  group_by(anio) |> mutate(pct = valor / sum(valor)) |> ungroup()
write_excel_csv(destino, "resultados/eda_destino_cosecha.csv")

g2 <- ggplot(destino, aes(factor(anio), pct, fill = destino)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = percent(pct, 1)), position = position_stack(vjust = 0.5), color = "white", size = 3.5) +
  scale_y_continuous(labels = percent) +
  scale_fill_manual(values = c("Venta" = "#2a7f62", "Consumo del hogar" = "#d08c34",
                               "Semilla, trueque y otros" = "#8a8a8a")) +
  labs(title = "¿A dónde va la cosecha de los productores de Puno?",
       subtitle = "Porcentaje del valor de la producción (ponderado con factor de expansión)",
       x = "Año", y = NULL, fill = NULL) + tema
guardar(g2, "02_destino_cosecha.png")

# --- 4. Productividad por provincia -------------------------------------------
g3 <- base |>
  mutate(nombre_provincia = reorder(nombre_provincia, y_log_productividad, median)) |>
  ggplot(aes(y_log_productividad, nombre_provincia)) +
  geom_boxplot(fill = "#cfe6dc", outlier.alpha = 0.3) +
  labs(title = "Productividad agrícola por provincia",
       x = "log(S/ por hectárea cultivada)", y = NULL) + tema
guardar(g3, "03_productividad_por_provincia.png", 8, 6)

# --- 5. Riego y fertilizantes: ¿marcan diferencia? ---------------------------
g4 <- base |>
  select(y_log_productividad, `Riego` = tiene_riego, `Fertilizantes` = fertiliza) |>
  pivot_longer(-y_log_productividad, names_to = "factor", values_to = "grupo") |>
  ggplot(aes(grupo, y_log_productividad, fill = grupo)) +
  geom_boxplot(show.legend = FALSE, outlier.alpha = 0.3) +
  facet_wrap(~ factor, scales = "free_x") +
  scale_fill_manual(values = c("Con riego" = "#2a7f62", "Solo secano" = "#d08c34",
                               "Usa fertilizantes" = "#2a7f62", "No usa" = "#d08c34")) +
  labs(title = "Riego y fertilizantes frente a la productividad",
       x = NULL, y = "log(S/ por hectárea cultivada)") + tema
guardar(g4, "04_riego_fertilizantes.png")

# --- 6. Altitud vs productividad ---------------------------------------------
g5 <- ggplot(base, aes(altitud, y_log_productividad)) +
  geom_point(alpha = 0.25, color = "#2a7f62") +
  geom_smooth(method = "loess", se = TRUE, color = "#d08c34") +
  labs(title = "Altitud y productividad agrícola",
       x = "Altitud de la vivienda (m s. n. m.)", y = "log(S/ por hectárea cultivada)") + tema
guardar(g5, "05_altitud_productividad.png")

# --- 7. Tamaño de la chacra vs productividad ---------------------------------
g6 <- ggplot(base, aes(ha_cultivo, y_log_productividad)) +
  geom_point(alpha = 0.25, color = "#2a7f62") +
  geom_smooth(method = "loess", se = TRUE, color = "#d08c34") +
  scale_x_log10(labels = label_number(accuracy = 0.01)) +
  labs(title = "Tamaño de la chacra y productividad",
       subtitle = "Las chacras muy pequeñas muestran productividades extremas",
       x = "Hectáreas cultivadas (escala log)", y = "log(S/ por hectárea cultivada)") + tema
guardar(g6, "06_hectareas_productividad.png")

# --- 8. Correlación de cada predictora numérica con el objetivo --------------
excluir <- c("anio", "factor_expansion", "y_log_productividad", "latitud", "longitud")
num_vars <- base |>
  select(where(is.numeric), -starts_with("resp_"), -any_of(excluir)) |>
  select(where(~ sd(.x, na.rm = TRUE) > 0))
cor_y <- tibble(variable = names(num_vars),
                correlacion = sapply(num_vars, function(x)
                  cor(x, base$y_log_productividad, method = "spearman", use = "complete.obs"))) |>
  arrange(desc(abs(correlacion)))
write_excel_csv(cor_y, "resultados/eda_correlaciones_spearman.csv")

g7 <- cor_y |> slice_head(n = 20) |>
  mutate(variable = reorder(variable, correlacion)) |>
  ggplot(aes(correlacion, variable, fill = correlacion > 0)) +
  geom_col(show.legend = FALSE) +
  scale_fill_manual(values = c("TRUE" = "#2a7f62", "FALSE" = "#d08c34")) +
  labs(title = "Variables más asociadas a la productividad",
       subtitle = "Correlación de Spearman con log(S/ por ha) — top 20",
       x = "Correlación", y = NULL) + tema
guardar(g7, "07_correlaciones.png", 8, 6)

# --- 9. Casos extremos (para decidir el filtro antes de modelar) -------------
q <- quantile(base$y_log_productividad, c(0.01, 0.99))
extremos <- base |>
  summarise(chacras_menores_005_ha = sum(ha_cultivo < 0.05),
            bajo_p1 = sum(y_log_productividad < q[1]),
            sobre_p99 = sum(y_log_productividad > q[2]))
cat("\nCasos extremos:\n"); print(extremos)
write_excel_csv(extremos, "resultados/eda_casos_extremos.csv")

cat("\nListo: figuras en 'figs/' y tablas en 'resultados/'.\n")