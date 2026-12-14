# =============================================================================
# 05_figuras_diapositivas.R
# Reproduce cada diapositiva del curso "Búsqueda de hiperparámetros" con los
# resultados REALES de este proyecto (productividad agrícola en Puno).
# En el video: se muestra la diapositiva del curso y luego su versión con nuestros datos.
#
# Entrada : resultados/*.csv generados por 04_busqueda_hiperparametros.R
# Salida  : figs/D02..D15_*.png  (el número = n.º de diapositiva del curso)
# Autora  : Tania Karin Butrón Maquera
# =============================================================================

paquetes <- c("dplyr", "tidyr", "ggplot2", "scales", "readr")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(ggplot2); library(scales); library(readr)
})
dir.create("figs", showWarnings = FALSE)

TEAL <- "#1d6b72"; TEAL2 <- "#4f9a9f"; TEAL_CLARO <- "#cfe3e4"; NARANJA <- "#e0a33b"; GRIS <- "#9a9a9a"
tema <- theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", color = TEAL, size = 17),
        plot.subtitle = element_text(color = "grey30"),
        plot.caption = element_text(color = "grey45", size = 9, hjust = 0),
        panel.grid.minor = element_blank(), legend.position = "right")
guardar <- function(g, nombre, ancho = 9, alto = 5.2) {
  ggsave(file.path("figs", nombre), g, width = ancho, height = alto, dpi = 160, bg = "white")
  cat("  figura:", nombre, "\n")
}
f3 <- function(x) formatC(x, format = "f", digits = 3, decimal.mark = ",")
lr_lab <- function(x) formatC(x, format = "g", digits = 2, decimal.mark = ",")
nota <- "Proyecto: productividad agrícola en Puno, ENAHO 2022-2025 · XGBoost · RMSE en log(S/ por ha): menor es mejor"

# --- Datos ---------------------------------------------------------------------
met   <- read_csv("resultados/metricas_busquedas.csv", show_col_types = FALSE) |> filter(.metric == "rmse")
plieg <- read_csv("resultados/metricas_por_pliegue.csv", show_col_types = FALSE)
tabla <- read_csv("resultados/tabla_comparacion_metodos.csv", show_col_types = FALSE)
anid  <- if (file.exists("resultados/anidada_por_pliegue.csv"))
  read_csv("resultados/anidada_por_pliegue.csv", show_col_types = FALSE) else NULL

malla <- met |> filter(metodo == "Malla 5x5")
aleat <- met |> filter(metodo == "Aleatoria")
mejor_malla <- malla |> slice_min(mean, n = 1, with_ties = FALSE)
mejor_aleat <- aleat |> slice_min(mean, n = 1, with_ties = FALSE)
rmse_nulo <- tabla$rmse_cv[tabla$metodo == "Modelo nulo (promedio)"]

# --- D02. Parámetros e hiperparámetros ----------------------------------------
cajas <- tibble(
  x = c(1, 4, 7), y = 0,
  etiqueta = c("Datos\n2022-2024\n(productores)", "XGBoost\n500 árboles", "Parámetros\n(divisiones de\ncada árbol)"),
  fill = c("grey85", "white", TEAL_CLARO))
perillas <- tibble(x = c(3.4, 4.6), y = 1.55,
                   etiqueta = c("tasa de\naprendizaje", "profundidad\ndel árbol"))
g <- ggplot() +
  geom_tile(data = cajas, aes(x, y, fill = fill), width = 2.2, height = 1.3, color = TEAL, linewidth = 1) +
  scale_fill_identity() +
  geom_text(data = cajas, aes(x, y, label = etiqueta), size = 4.2, lineheight = 0.9) +
  geom_segment(aes(x = c(2.15, 5.15), xend = c(2.85, 5.85), y = 0, yend = 0),
               arrow = arrow(length = unit(0.25, "cm")), linewidth = 1, color = "grey40") +
  geom_point(data = perillas, aes(x, y), shape = 21, size = 16, fill = TEAL_CLARO, color = TEAL, stroke = 1.5) +
  geom_text(data = perillas, aes(x, y - 0.62, label = etiqueta), color = NARANJA, fontface = "bold", size = 3.8, lineheight = 0.85) +
  annotate("text", x = 4, y = 2.35, label = "Hiperparámetros: los fijo YO antes de entrenar",
           color = NARANJA, fontface = "bold", size = 4.4) +
  annotate("text", x = 7, y = -1.05, label = "Parámetros: los aprende el modelo",
           color = TEAL, fontface = "bold", size = 4.2) +
  coord_cartesian(xlim = c(-0.2, 8.2), ylim = c(-1.3, 2.6)) +
  labs(title = "Parámetros e hiperparámetros: nuestro modelo", caption = nota) +
  theme_void(base_size = 13) +
  theme(plot.title = element_text(face = "bold", color = TEAL, size = 17),
        plot.caption = element_text(color = "grey45", size = 9, hjust = 0))
guardar(g, "D02_parametros_hiperparametros.png")

# --- D04. Una perilla cambia todo ---------------------------------------------
curva <- malla |> filter(tree_depth == mejor_malla$tree_depth) |> arrange(learn_rate)
peor <- curva |> slice_max(mean, n = 1, with_ties = FALSE)
g <- ggplot(curva, aes(learn_rate, mean)) +
  geom_hline(yintercept = rmse_nulo, linetype = "dotted", color = GRIS) +
  annotate("text", x = max(curva$learn_rate), y = rmse_nulo, label = paste("modelo nulo (promedio):", f3(rmse_nulo)),
           vjust = -0.6, hjust = 1, color = GRIS, size = 3.6) +
  geom_line(color = NARANJA, linewidth = 1.3) +
  geom_point(color = NARANJA, size = 3.5) +
  geom_point(data = mejor_malla, shape = 21, size = 9, stroke = 1.6, color = TEAL, fill = NA) +
  geom_label(data = mejor_malla, aes(label = paste("mejor:", f3(mean))), vjust = -1.1, color = TEAL,
             fontface = "bold", size = 4.5, label.size = 0, fill = "white") +
  geom_text(data = peor, aes(label = f3(mean)), hjust = -0.3, color = NARANJA, fontface = "bold", size = 4.5) +
  scale_x_log10(breaks = curva$learn_rate, labels = lr_lab) +
  labs(title = "Una perilla cambia todo",
       subtitle = sprintf("Error por validación cruzada según la tasa de aprendizaje (profundidad fija = %d)",
                          mejor_malla$tree_depth),
       x = "Tasa de aprendizaje (escala log)", y = "RMSE (CV)", caption = nota) + tema
guardar(g, "D04_una_perilla.png")

# --- D06. Cada punto: validación cruzada ---------------------------------------
pl_best <- plieg |> filter(metodo == "Malla 5x5", .config == mejor_malla$.config) |>
  arrange(pliegue) |> mutate(fila = row_number())
k <- nrow(pl_best)
n_comb <- nrow(malla)
celdas <- expand_grid(fila = 1:k, col = 1:k) |> mutate(validacion = fila == col)
g <- ggplot(celdas, aes(col, -fila, fill = validacion)) +
  geom_tile(color = "white", linewidth = 1.2, width = 0.95, height = 0.85) +
  scale_fill_manual(values = c("TRUE" = NARANJA, "FALSE" = TEAL), guide = "none") +
  geom_text(data = pl_best, aes(x = k + 0.7, y = -fila, label = f3(rmse)),
            inherit.aes = FALSE, hjust = 0, color = "grey25", size = 4) +
  annotate("point", x = -0.6, y = -(k + 1) / 2, size = 9, color = TEAL) +
  annotate("segment", x = -0.1, xend = 0.35, y = -(k + 1) / 2, yend = -(k + 1) / 2,
           arrow = arrow(length = unit(0.25, "cm")), color = "grey40", linewidth = 1) +
  annotate("text", x = k + 2.6, y = -(k + 1) / 2, label = paste("→", f3(mean(pl_best$rmse))),
           color = TEAL, fontface = "bold", size = 7, hjust = 0) +
  annotate("text", x = (k + 1) / 2, y = -(k + 1.3), label = sprintf("%d combinaciones × %d pliegues = %d ajustes", n_comb, k, n_comb * k),
           color = NARANJA, size = 6.5) +
  annotate("text", x = -0.6, y = -(k + 1) / 2 + 0.8, size = 3.4, color = TEAL,
           label = sprintf("tasa %s\nprofundidad %d", lr_lab(mejor_malla$learn_rate), mejor_malla$tree_depth)) +
  coord_cartesian(xlim = c(-1.5, k + 4.6), ylim = c(-(k + 1.7), 0.2)) +
  labs(title = "Cada punto: validación cruzada",
       subtitle = "Una combinación se entrena 5 veces; en cada vuelta un pliegue distinto (naranja) evalúa. Pliegues agrupados por conglomerado.",
       caption = nota) +
  theme_void(base_size = 13) +
  theme(plot.title = element_text(face = "bold", color = TEAL, size = 17),
        plot.subtitle = element_text(color = "grey30", size = 10),
        plot.caption = element_text(color = "grey45", size = 9, hjust = 0))
guardar(g, "D06_validacion_cruzada.png")

# --- D07. Mapa del error (malla) -------------------------------------------------
g <- ggplot(malla, aes(factor(lr_lab(learn_rate), levels = lr_lab(sort(unique(learn_rate)))),
                       factor(tree_depth), fill = mean)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = f3(mean), color = mean > median(mean)), size = 3.8, show.legend = FALSE) +
  scale_color_manual(values = c("TRUE" = "grey20", "FALSE" = "white")) +
  geom_tile(data = mejor_malla, fill = NA, color = NARANJA, linewidth = 2) +
  scale_fill_gradient(low = TEAL, high = "#eef5f5", name = "RMSE (CV)") +
  labs(title = "Mapa del error: búsqueda en malla 5 × 5",
       subtitle = sprintf("Mejor combinación (recuadro): tasa %s y profundidad %d, RMSE %s",
                          lr_lab(mejor_malla$learn_rate), mejor_malla$tree_depth, f3(mejor_malla$mean)),
       x = "Tasa de aprendizaje", y = "Profundidad del árbol", caption = nota) + tema +
  theme(panel.grid = element_blank())
guardar(g, "D07_mapa_malla.png")

# --- D08. Escala logarítmica -----------------------------------------------------
vals <- sort(unique(malla$learn_rate))
esc <- bind_rows(tibble(escala = "1. Escala lineal: casi todo se amontona cerca de 0", x = vals),
                 tibble(escala = "2. Escala logarítmica: valores igual de espaciados  ✓", x = vals))
g <- ggplot(esc |> mutate(xx = if_else(grepl("^1", escala), x, log10(x))), aes(xx, 0)) +
  geom_hline(yintercept = 0, color = "grey50") +
  geom_point(aes(color = escala), size = 5, show.legend = FALSE) +
  geom_text(aes(label = lr_lab(x)), vjust = 2.2, size = 3.8, check_overlap = TRUE) +
  scale_color_manual(values = c(NARANJA, TEAL)) +
  facet_wrap(~ escala, ncol = 1, scales = "free_x") +
  labs(title = "Escala logarítmica",
       subtitle = "Los 5 valores de la tasa de aprendizaje que probó la malla",
       x = NULL, y = NULL, caption = nota) + tema +
  theme(axis.text = element_blank(), panel.grid = element_blank(),
        strip.text = element_text(face = "bold", size = 12, hjust = 0))
guardar(g, "D08_escala_log.png", 9, 4.5)

# --- D09. Búsqueda aleatoria -----------------------------------------------------
g <- ggplot(aleat, aes(learn_rate, tree_depth, fill = mean)) +
  geom_point(shape = 21, size = 5, color = "grey40") +
  geom_point(data = mejor_aleat, shape = 21, size = 11, stroke = 1.8, color = NARANJA, fill = NA) +
  geom_label(data = mejor_aleat, aes(label = paste("mejor:", f3(mean))), vjust = -1.2, color = NARANJA,
             fontface = "bold", size = 4.6, fill = "white", label.size = 0) +
  scale_x_log10(labels = lr_lab) +
  scale_y_continuous(breaks = 1:10) +
  scale_fill_gradient(low = TEAL, high = "#eef5f5", name = "RMSE (CV)") +
  labs(title = "Búsqueda aleatoria: 25 combinaciones sorteadas",
       subtitle = "Tasa de aprendizaje log-uniforme; profundidad entera uniforme",
       x = "Tasa de aprendizaje (escala log)", y = "Profundidad del árbol", caption = nota) + tema
guardar(g, "D09_busqueda_aleatoria.png")

# --- D10. Mismo presupuesto, más valores ----------------------------------------
comp <- bind_rows(malla |> mutate(panel = "Malla 5 × 5"), aleat |> mutate(panel = "Aleatoria")) |>
  mutate(panel = factor(panel, levels = c("Malla 5 × 5", "Aleatoria")))
distintos <- comp |> group_by(panel) |> summarise(n = n_distinct(signif(learn_rate, 6)))
g <- ggplot(comp, aes(learn_rate, tree_depth)) +
  geom_point(color = TEAL, size = 3.2) +
  geom_rug(sides = "b", color = NARANJA, linewidth = 1, length = unit(0.05, "npc")) +
  geom_text(data = distintos, aes(x = 0.012, y = 11.3, label = paste(n, "valores distintos de la tasa")),
            color = NARANJA, fontface = "bold", size = 4.6, inherit.aes = FALSE) +
  scale_x_log10(labels = lr_lab) +
  scale_y_continuous(breaks = 1:10, limits = c(0.5, 11.8)) +
  facet_wrap(~ panel) +
  labs(title = "Mismo presupuesto, más valores",
       subtitle = "Ambas búsquedas evalúan 25 combinaciones; las marcas naranjas son los valores probados de la tasa",
       x = "Tasa de aprendizaje (escala log)", y = "Profundidad del árbol", caption = nota) + tema +
  theme(strip.text = element_text(face = "bold", size = 13))
guardar(g, "D10_mismo_presupuesto.png", 10, 5.2)

# --- D11. Optimismo del máximo (aquí: del mínimo error) -------------------------
honesto <- if (!is.null(anid)) mean(anid$rmse) else NA
opt <- malla |> arrange(.config) |> mutate(i = row_number())
mejor_o <- opt |> slice_min(mean, n = 1, with_ties = FALSE)
ylim_o <- c(mejor_o$mean - 0.04, mejor_o$mean + 0.16)
g <- ggplot(opt, aes(i, mean)) +
  geom_point(color = NARANJA, size = 4, alpha = 0.85) +
  geom_point(data = mejor_o, shape = 21, size = 11, stroke = 1.8, color = NARANJA, fill = NA) +
  annotate("text", x = mejor_o$i, y = mejor_o$mean, vjust = 2.6, size = 4, fontface = "bold", color = NARANJA,
           label = sprintf("elegida: %s", f3(mejor_o$mean))) +
  coord_cartesian(ylim = ylim_o) +
  labs(title = "Optimismo del máximo (aquí: del menor error)",
       subtitle = "Cada punto: RMSE por validación cruzada de una combinación de la malla (zoom a las mejores)",
       x = "Combinación evaluada", y = "RMSE (CV)", caption = nota) + tema
if (!is.na(honesto)) {
  g <- g +
    geom_hline(yintercept = honesto, linetype = "dashed", color = TEAL, linewidth = 1) +
    annotate("label", x = 1, y = honesto, vjust = -0.4, hjust = 0, color = TEAL, size = 3.8, label.size = 0,
             label = sprintf("validación anidada (honesta): %s  ·  diferencia: %s", f3(honesto), f3(honesto - mejor_o$mean)))
}
guardar(g, "D11_optimismo_maximo.png")

# --- D12. Validación anidada -----------------------------------------------------
if (!is.null(anid)) {
  K <- nrow(anid)
  celdas <- expand_grid(fila = 1:K, col = 1:K) |> mutate(evalua = fila == col)
  g <- ggplot(celdas, aes(col, -fila, fill = evalua)) +
    geom_tile(color = "white", width = 0.95, height = 0.8) +
    scale_fill_manual(values = c("TRUE" = NARANJA, "FALSE" = TEAL), guide = "none") +
    annotate("text", x = K + 0.9, y = -(1:K), label = "malla 5×5\ninterna", size = 3, color = TEAL, lineheight = 0.85) +
    annotate("text", x = K + 1.9, y = -(1:K), label = f3(anid$rmse), color = NARANJA, fontface = "bold", size = 5, hjust = 0) +
    annotate("segment", x = K + 1.85, xend = K + 2.9, y = -(K + 0.55), yend = -(K + 0.55), linewidth = 1) +
    annotate("text", x = K + 1.9, y = -(K + 1), hjust = 0, color = TEAL, fontface = "bold", size = 6.5,
             label = f3(mean(anid$rmse))) +
    coord_cartesian(xlim = c(0.4, K + 3.4), ylim = c(-(K + 1.4), -0.4)) +
    labs(title = "Validación anidada",
         subtitle = "Ciclo externo: 5 pliegues estiman el error · ciclo interno: en cada uno se repite la búsqueda completa (625 ajustes)",
         caption = nota) +
    theme_void(base_size = 13) +
    theme(plot.title = element_text(face = "bold", color = TEAL, size = 17),
          plot.subtitle = element_text(color = "grey30", size = 10),
          plot.caption = element_text(color = "grey45", size = 9, hjust = 0))
  guardar(g, "D12_validacion_anidada.png")
}

# --- D13. Resultados -------------------------------------------------------------
res <- tibble(
  barra = c("Malla", "Aleatoria", "Anidada", "Prueba 2025"),
  rmse = c(tabla$rmse_cv[tabla$metodo == "Malla 5x5"], tabla$rmse_cv[tabla$metodo == "Aleatoria"],
           honesto, tabla$rmse_prueba[tabla$metodo == "Malla 5x5"]),
  tipo = c("cv", "cv", "anidada", "prueba")) |>
  filter(!is.na(rmse)) |>
  mutate(barra = factor(barra, levels = barra))
g <- ggplot(res, aes(barra, rmse, fill = tipo)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = f3(rmse)), vjust = -0.5, fontface = "bold", size = 5) +
  scale_fill_manual(values = c(cv = TEAL2, anidada = NARANJA, prueba = GRIS)) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Resultados",
       subtitle = "Mejor RMSE de cada búsqueda vs. estimación honesta (anidada) y error real en 2025",
       x = NULL, y = "RMSE", caption = nota) + tema +
  theme(axis.text.x = element_text(face = "bold", size = 13))
guardar(g, "D13_resultados.png", 8, 5.2)

# --- D14. Flujo completo ---------------------------------------------------------
best_final <- tabla |> filter(!is.na(tree_depth)) |> slice_min(rmse_prueba, n = 1, with_ties = FALSE)
g <- ggplot() +
  annotate("rect", xmin = 0, xmax = 2.2, ymin = 1.15, ymax = 1.55, fill = "grey80") +
  annotate("text", x = 1.1, y = 1.35, label = "2022-2025: 4 años de ENAHO", size = 3.4) +
  annotate("rect", xmin = 0, xmax = 1.65, ymin = 0.55, ymax = 0.95, fill = TEAL) +
  annotate("text", x = 0.82, y = 0.75, label = "entrena 2022-2024", color = "white", size = 3.3) +
  annotate("rect", xmin = 1.7, xmax = 2.2, ymin = 0.55, ymax = 0.95, fill = NARANJA) +
  annotate("text", x = 1.95, y = 0.75, label = "2025", color = "white", size = 3.3, fontface = "bold") +
  geom_point(data = expand_grid(x = seq(3, 4.2, length.out = 5), y = seq(0.55, 1.55, length.out = 5)),
             aes(x, y), color = TEAL, size = 2.6) +
  annotate("point", x = 4.2, y = 0.55, shape = 21, size = 6, stroke = 1.5, color = NARANJA) +
  annotate("text", x = 3.6, y = 1.8, label = "búsqueda + CV agrupada", size = 3.4) +
  annotate("rect", xmin = 5.1, xmax = 6.7, ymin = 0.85, ymax = 1.25, fill = TEAL) +
  annotate("text", x = 5.9, y = 1.5, label = "λ*", color = NARANJA, size = 6, fontface = "italic") +
  annotate("text", x = 5.9, y = 1.05, label = "reentrena con\n2022-2024", color = "white", size = 3, lineheight = 0.85) +
  annotate("rect", xmin = 7.5, xmax = 8.1, ymin = 0.85, ymax = 1.25, fill = NARANJA) +
  annotate("text", x = 8.3, y = 1.05, label = f3(best_final$rmse_prueba), color = TEAL, fontface = "bold",
           size = 8, hjust = 0) +
  annotate("text", x = 8.3, y = 0.7, label = paste("RMSE en 2025 ·", best_final$metodo), size = 3.4, hjust = 0) +
  annotate("segment", x = c(2.4, 4.5, 6.9), xend = c(2.8, 4.9, 7.3), y = 1.05, yend = 1.05,
           arrow = arrow(length = unit(0.25, "cm")), linewidth = 1, color = "grey40") +
  annotate("point", x = c(1.1, 3.6, 5.9, 7.8), y = 0.1, size = 11, color = TEAL) +
  annotate("text", x = c(1.1, 3.6, 5.9, 7.8), y = 0.1, label = 1:4, color = "white", fontface = "bold", size = 5) +
  coord_cartesian(xlim = c(-0.1, 10), ylim = c(-0.1, 1.95)) +
  labs(title = "Flujo completo", caption = nota) +
  theme_void(base_size = 13) +
  theme(plot.title = element_text(face = "bold", color = TEAL, size = 17),
        plot.caption = element_text(color = "grey45", size = 9, hjust = 0))
guardar(g, "D14_flujo_completo.png", 10, 4.5)

# --- D15. Reducción sucesiva (carreras) ------------------------------------------
carr <- plieg |> filter(metodo == "Carreras ANOVA")
if (nrow(carr) > 0) {
  # Las carreras evalúan primero 3 pliegues con todas las configuraciones (burn-in)
  # y luego, pliegue a pliegue, solo las que siguen compitiendo
  vivas <- carr |> count(pliegue, name = "configuraciones") |> arrange(desc(configuraciones)) |>
    mutate(paso = row_number())
  g <- ggplot(vivas, aes(configuraciones, factor(paso, levels = rev(paso)))) +
    geom_col(fill = TEAL, width = 0.65) +
    geom_col(data = vivas |> slice_tail(n = 1), fill = NARANJA, width = 0.65) +
    geom_text(aes(label = configuraciones), hjust = -0.4, color = NARANJA, fontface = "bold", size = 5) +
    scale_y_discrete(labels = function(x) paste("Ronda", x)) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
    labs(title = "Reducción sucesiva en la práctica: carreras ANOVA",
         subtitle = sprintf("Configuraciones que siguen en carrera (un pliegue por ronda): %d ajustes en vez de %d",
                            nrow(carr), 25 * nrow(vivas)),
         x = "Configuraciones evaluadas", y = NULL, caption = nota) + tema
  guardar(g, "D15_reduccion_sucesiva.png", 9, 4.8)
}

cat("\nListo: figuras D02-D15 en 'figs/'. Úsalas junto a cada diapositiva del curso.\n")