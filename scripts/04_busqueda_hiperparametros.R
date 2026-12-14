# =============================================================================
# 04_busqueda_hiperparametros.R
# Búsqueda de hiperparámetros para predecir la productividad agrícola en Puno
# (ENAHO 2022-2025) con XGBoost y tidymodels.
#
# Métodos comparados (mismo espacio de búsqueda y mismo presupuesto = 25 configuraciones):
#   0. Referencias: modelo nulo (promedio) y XGBoost con valores por defecto
#   1. Búsqueda en malla (grid search)        -> tune_grid + grid_regular (5 x 5)
#   2. Búsqueda aleatoria (random search)     -> tune_grid + grid_random (25)
#   3. Optimización bayesiana (mejora esperada)-> tune_bayes (5 iniciales + 20)
#   4. Carreras (racing, idea de reducción sucesiva) -> finetune::tune_race_anova
#   5. Validación anidada: estima el "optimismo del máximo"
#
# Buenas prácticas de la lectura del curso:
#   - Preprocesamiento dentro de un pipeline (recipe) que se reajusta en cada pliegue
#   - Pliegues agrupados por conglomerado (datos con grupos)
#   - Escala logarítmica para la tasa de aprendizaje
#   - Presupuesto explícito y semillas fijas
#   - Conjunto de prueba independiente: año 2025, usado UNA sola vez al final
#
# Entrada : datos_procesados/base_productores_puno_2022_2025.rds
# Salida  : figs/08..13_*.png, resultados/*.csv, resultados/modelo_final.rds
# Autora  : Tania Karin Butrón Maquera
# =============================================================================

# --- 0. Configuración --------------------------------------------------------
HACER_ANIDADA <- TRUE   # validación anidada (la más lenta: 625 ajustes). Pon FALSE para ir rápido.
PRESUPUESTO   <- 25     # n.º de configuraciones por método (malla 5 x 5 = 25)
SEMILLA       <- 2026

paquetes <- c("tidymodels", "finetune", "xgboost", "GPfit", "dplyr", "tidyr",
              "ggplot2", "scales", "readr")
faltan <- paquetes[!paquetes %in% rownames(installed.packages())]
if (length(faltan) > 0) install.packages(faltan)
suppressPackageStartupMessages({
  library(tidymodels); library(finetune); library(xgboost)
  library(dplyr); library(tidyr); library(ggplot2); library(scales); library(readr)
})
tidymodels_prefer()
dir.create("figs", showWarnings = FALSE)
dir.create("resultados", showWarnings = FALSE)

tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
guardar <- function(g, nombre, ancho = 8, alto = 5) {
  ggsave(file.path("figs", nombre), g, width = ancho, height = alto, dpi = 150, bg = "white")
  cat("  figura:", nombre, "\n")
}
# En las carreras, collect_metrics() oculta por defecto las configuraciones eliminadas
metricas_de <- function(res) {
  if (inherits(res, "tune_race")) collect_metrics(res, all_configs = TRUE) else collect_metrics(res)
}
cronometrar <- function(expr) {
  t0 <- Sys.time(); res <- force(expr)
  list(res = res, seg = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

# --- 1. Datos y filtros (decididos en el EDA) --------------------------------
base <- readRDS("datos_procesados/base_productores_puno_2022_2025.rds")

datos <- base |> filter(ha_cultivo >= 0.05)              # quita huertos < 500 m2
lim   <- quantile(datos$y_log_productividad, c(0.01, 0.99))
datos <- datos |> filter(between(y_log_productividad, lim[1], lim[2]))  # recorta 1% extremo
cat("Productores tras filtros:", nrow(datos), "de", nrow(base), "\n")

predictoras <- c(
  # cultivos
  "n_cultivos", "cultiva_papa", "cultiva_quinua", "cultiva_canihua", "cultiva_cebada",
  "cultiva_haba", "cultiva_avena", "cultiva_oca", "cultiva_maiz",
  # tierra y parcelas
  "n_parcelas", "log_ha_cultivo", "pct_parc_pastos", "pct_parc_descanso",
  "pct_riego_tecnificado", "pct_riego_gravedad", "pct_secano", "pct_riego_pozo",
  "pct_tierra_propia", "pct_alquila_o_partir", "pct_con_titulo", "titulo_sin_dato",
  # actividad e insumos
  "cria_animales", "actividad_permanente", "hace_subproductos",
  "gasto_semillas", "gasto_fertilizantes", "gasto_pesticidas", "gasto_peones",
  "gasto_agua_riego", "gasto_asist_tecnica", "gasto_maquinaria",
  # territorio y vivienda
  "provincia", "estrato", "altitud", "latitud", "longitud",
  "tiene_electricidad", "tiene_celular", "tiene_internet",
  "agua_red_publica", "desague_red_publica", "piso_tierra",
  # productor y hogar
  "productor_mujer", "productor_edad", "productor_jefe", "lengua_materna",
  "nivel_educativo", "usa_internet", "miembros_hogar")

datos <- datos |>
  select(anio, conglome, y_log_productividad, all_of(predictoras)) |>
  mutate(provincia = factor(provincia), lengua_materna = factor(lengua_materna))

# --- 2. División temporal: entrenar 2022-2024, probar 2025 -------------------
entren <- datos |> filter(anio <= 2024) |> select(-anio)
prueba <- datos |> filter(anio == 2025) |> select(-anio)
cat("Entrenamiento (2022-2024):", nrow(entren), "| Prueba (2025):", nrow(prueba), "\n")

# Pliegues agrupados por conglomerado: hogares vecinos no se reparten entre pliegues
set.seed(SEMILLA)
pliegues <- group_vfold_cv(entren, group = conglome, v = 5)

# --- 3. Pipeline: receta + modelo --------------------------------------------
receta <- recipe(y_log_productividad ~ ., data = entren) |>
  update_role(conglome, new_role = "grupo") |>
  step_log(starts_with("gasto_"), offset = 1) |>
  step_impute_median(all_numeric_predictors()) |>
  step_novel(all_nominal_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors())

modelo_tune <- boost_tree(trees = 500, learn_rate = tune(), tree_depth = tune()) |>
  set_engine("xgboost") |> set_mode("regression")
flujo <- workflow() |> add_recipe(receta) |> add_model(modelo_tune)

# Espacio de búsqueda: tasa de aprendizaje en ESCALA LOG (10^-3 a 10^-0.5) y profundidad 1-10
espacio <- extract_parameter_set_dials(flujo) |>
  update(learn_rate = learn_rate(range = c(-3, -0.5)),
         tree_depth = tree_depth(range = c(1L, 10L)))

metricas <- metric_set(rmse, rsq, mae)

# --- 4. Referencias ------------------------------------------------------------
cat("\n[0] Referencias\n")
flujo_nulo <- workflow() |> add_recipe(receta) |>
  add_model(null_model() |> set_engine("parsnip") |> set_mode("regression"))
r_nulo <- cronometrar(fit_resamples(flujo_nulo, pliegues, metrics = metricas))

flujo_def <- workflow() |> add_recipe(receta) |>
  add_model(boost_tree(trees = 500) |> set_engine("xgboost") |> set_mode("regression"))
set.seed(SEMILLA)
r_def <- cronometrar(fit_resamples(flujo_def, pliegues, metrics = metricas))

# --- 5. Métodos de búsqueda -----------------------------------------------------
cat("[1] Búsqueda en malla 5 x 5\n")
malla <- grid_regular(espacio, levels = 5)
set.seed(SEMILLA)
r_malla <- cronometrar(tune_grid(flujo, pliegues, grid = malla, metrics = metricas))

cat("[2] Búsqueda aleatoria (", PRESUPUESTO, " puntos)\n")
set.seed(SEMILLA)
aleatoria <- grid_random(espacio, size = PRESUPUESTO)
set.seed(SEMILLA)
r_aleat <- cronometrar(tune_grid(flujo, pliegues, grid = aleatoria, metrics = metricas))

cat("[3] Optimización bayesiana (5 iniciales + 20 iteraciones, mejora esperada)\n")
set.seed(SEMILLA)
r_bayes <- cronometrar(tune_bayes(flujo, pliegues, param_info = espacio,
                                  initial = 5, iter = PRESUPUESTO - 5,
                                  metrics = metricas, objective = exp_improve(),
                                  control = control_bayes(no_improve = PRESUPUESTO, seed = SEMILLA)))

cat("[4] Carreras ANOVA (descarta configuraciones malas tras 3 pliegues)\n")
set.seed(SEMILLA)
r_carrera <- cronometrar(tune_race_anova(flujo, pliegues, grid = aleatoria, metrics = metricas,
                                         control = control_race(burn_in = 3)))

# --- 6. Tabla comparativa (validación cruzada + prueba 2025) ------------------
evaluar_en_prueba <- function(flujo_final) {
  ajuste <- fit(flujo_final, entren)
  pred <- predict(ajuste, prueba) |> bind_cols(prueba |> select(y_log_productividad))
  list(ajuste = ajuste,
       m = metricas(pred, truth = y_log_productividad, estimate = .pred))
}

resumir_busqueda <- function(nombre, r) {
  cm   <- metricas_de(r$res) |> filter(.metric == "rmse")
  best <- select_best(r$res, metric = "rmse")
  ev   <- evaluar_en_prueba(finalize_workflow(flujo, best))
  list(fila = tibble(
         metodo = nombre,
         configuraciones = nrow(cm),
         ajustes = sum(cm$n),
         learn_rate = signif(best$learn_rate, 3),
         tree_depth = best$tree_depth,
         rmse_cv = min(cm$mean),
         tiempo_seg = round(r$seg, 1),
         rmse_prueba = ev$m$.estimate[ev$m$.metric == "rmse"],
         r2_prueba   = ev$m$.estimate[ev$m$.metric == "rsq"],
         mae_prueba  = ev$m$.estimate[ev$m$.metric == "mae"]),
       ajuste = ev$ajuste)
}

ref <- function(nombre, r, flujo_ref) {
  cm <- collect_metrics(r$res)
  ev <- evaluar_en_prueba(flujo_ref)
  tibble(metodo = nombre, configuraciones = 1, ajustes = 5,
         learn_rate = NA, tree_depth = NA,
         rmse_cv = cm$mean[cm$.metric == "rmse"], tiempo_seg = round(r$seg, 1),
         rmse_prueba = ev$m$.estimate[ev$m$.metric == "rmse"],
         r2_prueba   = ev$m$.estimate[ev$m$.metric == "rsq"],
         mae_prueba  = ev$m$.estimate[ev$m$.metric == "mae"])
}

cat("\nEvaluando en el conjunto de prueba (2025)...\n")
busquedas <- list(
  "Malla 5x5"       = resumir_busqueda("Malla 5x5", r_malla),
  "Aleatoria"       = resumir_busqueda("Aleatoria", r_aleat),
  "Bayesiana"       = resumir_busqueda("Bayesiana", r_bayes),
  "Carreras ANOVA"  = resumir_busqueda("Carreras ANOVA", r_carrera))

tabla <- bind_rows(
  ref("Modelo nulo (promedio)", r_nulo, flujo_nulo),
  ref("XGBoost por defecto", r_def, flujo_def),
  bind_rows(lapply(busquedas, `[[`, "fila"))) |>
  mutate(across(c(rmse_cv, rmse_prueba, r2_prueba, mae_prueba), ~ round(.x, 4)),
         # error típico expresado como factor multiplicativo sobre S/ por ha
         error_factor_prueba = round(exp(mae_prueba), 2))

cat("\n===== COMPARACIÓN DE MÉTODOS =====\n")
print(tabla, width = Inf)
write_excel_csv(tabla, "resultados/tabla_comparacion_metodos.csv")

# --- 7. Validación anidada: optimismo del máximo -------------------------------
if (HACER_ANIDADA) {
  cat("\n[5] Validación anidada (5 externos x 5 internos x 25 = 625 ajustes)...\n")
  set.seed(SEMILLA + 1)
  externos <- group_vfold_cv(entren, group = conglome, v = 5)
  t0 <- Sys.time()
  rmse_ext <- sapply(externos$splits, function(sp) {
    d_in  <- analysis(sp); d_out <- assessment(sp)
    internos <- group_vfold_cv(d_in, group = conglome, v = 5)
    res_in <- tune_grid(flujo, internos, grid = malla, metrics = metric_set(rmse))
    aj <- fit(finalize_workflow(flujo, select_best(res_in, metric = "rmse")), d_in)
    p  <- predict(aj, d_out) |> bind_cols(d_out |> select(y_log_productividad))
    rmse_vec(p$y_log_productividad, p$.pred)
  })
  anidada <- tibble(
    estimacion = c("Mejor RMSE de la malla (optimista)", "Validación anidada (honesta)",
                   "Prueba 2025 (modelo final de malla)"),
    rmse = round(c(tabla$rmse_cv[tabla$metodo == "Malla 5x5"], mean(rmse_ext),
                   tabla$rmse_prueba[tabla$metodo == "Malla 5x5"]), 4),
    desv_est = round(c(NA, sd(rmse_ext), NA), 4))
  cat("Tiempo:", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), "seg\n")
  print(anidada)
  write_excel_csv(anidada, "resultados/validacion_anidada.csv")
}

# --- 7b. Guardar métricas (para las figuras tipo diapositiva del script 05) ----
metricas_todas <- bind_rows(
  metricas_de(r_malla$res)   |> mutate(metodo = "Malla 5x5"),
  metricas_de(r_aleat$res)   |> mutate(metodo = "Aleatoria"),
  metricas_de(r_bayes$res)   |> mutate(metodo = "Bayesiana"),
  metricas_de(r_carrera$res) |> mutate(metodo = "Carreras ANOVA")) |>
  select(metodo, learn_rate, tree_depth, .metric, mean, n, std_err, .config, any_of(".iter"))
write_excel_csv(metricas_todas, "resultados/metricas_busquedas.csv")

por_pliegue <- bind_rows(
  collect_metrics(r_malla$res, summarize = FALSE) |> mutate(metodo = "Malla 5x5"),
  collect_metrics(r_aleat$res, summarize = FALSE) |> mutate(metodo = "Aleatoria"),
  collect_metrics(r_carrera$res, summarize = FALSE, all_configs = TRUE) |> mutate(metodo = "Carreras ANOVA")) |>
  filter(.metric == "rmse") |>
  select(metodo, pliegue = id, learn_rate, tree_depth, rmse = .estimate, .config)
write_excel_csv(por_pliegue, "resultados/metricas_por_pliegue.csv")

if (HACER_ANIDADA) {
  write_excel_csv(tibble(pliegue_externo = seq_along(rmse_ext), rmse = rmse_ext),
                  "resultados/anidada_por_pliegue.csv")
}

# --- 8. Figuras -----------------------------------------------------------------
cat("\nGenerando figuras...\n")

# 8.1 Mapa de la malla (como en la clase: "mapa de exactitud", aquí de error)
cm_malla <- collect_metrics(r_malla$res) |> filter(.metric == "rmse")
mejor_m  <- cm_malla |> slice_min(mean, n = 1)
g8 <- ggplot(cm_malla, aes(factor(signif(learn_rate, 2)), factor(tree_depth), fill = mean)) +
  geom_tile(color = "white") +
  geom_text(aes(label = sprintf("%.3f", mean)), size = 3.2, color = "white") +
  geom_tile(data = mejor_m, fill = NA, color = "#d08c34", linewidth = 1.5) +
  scale_fill_viridis_c(direction = -1, name = "RMSE (CV)") +
  labs(title = "Búsqueda en malla 5 x 5: error por validación cruzada",
       subtitle = "Cada celda = 5 ajustes (pliegues). Recuadro naranja = mejor combinación",
       x = "Tasa de aprendizaje (escala log)", y = "Profundidad del árbol") + tema
guardar(g8, "08_mapa_malla.png")

# 8.2 Puntos explorados por cada método en el mismo espacio
explorados <- bind_rows(
  collect_metrics(r_malla$res)   |> mutate(metodo = "Malla 5x5"),
  collect_metrics(r_aleat$res)   |> mutate(metodo = "Aleatoria"),
  collect_metrics(r_bayes$res)   |> mutate(metodo = "Bayesiana"),
  metricas_de(r_carrera$res)     |> mutate(metodo = "Carreras ANOVA")) |>
  filter(.metric == "rmse") |>
  mutate(metodo = factor(metodo, levels = c("Malla 5x5", "Aleatoria", "Bayesiana", "Carreras ANOVA")))
g9 <- ggplot(explorados, aes(learn_rate, tree_depth, color = mean)) +
  geom_point(size = 3, alpha = 0.9) +
  scale_x_log10() +
  scale_color_viridis_c(direction = -1, name = "RMSE (CV)") +
  facet_wrap(~ metodo) +
  labs(title = "Mismo presupuesto (25 configuraciones), distinta exploración",
       subtitle = "La malla repite valores; la aleatoria prueba 25 valores distintos de cada hiperparámetro",
       x = "Tasa de aprendizaje (escala log)", y = "Profundidad del árbol") + tema
guardar(g9, "09_puntos_explorados.png", 9, 6)

# 8.3 Convergencia: mejor RMSE acumulado, aleatoria vs bayesiana
conv <- bind_rows(
  collect_metrics(r_aleat$res) |> filter(.metric == "rmse") |>
    mutate(evaluacion = row_number(), metodo = "Aleatoria"),
  collect_metrics(r_bayes$res) |> filter(.metric == "rmse") |>
    arrange(.iter) |> mutate(evaluacion = row_number(), metodo = "Bayesiana")) |>
  group_by(metodo) |> mutate(mejor_hasta_ahora = cummin(mean)) |> ungroup()
g10 <- ggplot(conv, aes(evaluacion, mejor_hasta_ahora, color = metodo)) +
  geom_step(linewidth = 1.1) + geom_point(aes(y = mean), alpha = 0.35) +
  scale_color_manual(values = c("Aleatoria" = "#8a8a8a", "Bayesiana" = "#2a7f62")) +
  labs(title = "¿Quién encuentra antes una buena configuración?",
       subtitle = "Línea: mejor RMSE acumulado · puntos: RMSE de cada evaluación",
       x = "N.º de configuración evaluada", y = "RMSE (CV)", color = NULL) + tema
guardar(g10, "10_convergencia_bayesiana.png")

# 8.4 Comparación final: RMSE en CV vs prueba 2025, y tiempo
comp <- tabla |>
  select(metodo, `Validación cruzada` = rmse_cv, `Prueba 2025` = rmse_prueba) |>
  pivot_longer(-metodo, names_to = "conjunto", values_to = "rmse") |>
  mutate(metodo = factor(metodo, levels = rev(tabla$metodo)))
g11 <- ggplot(comp, aes(rmse, metodo, fill = conjunto)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.3f", rmse)), position = position_dodge(width = 0.75),
            hjust = -0.1, size = 3.2) +
  scale_fill_manual(values = c("Validación cruzada" = "#8a8a8a", "Prueba 2025" = "#2a7f62")) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Error de cada método: validación cruzada vs. prueba 2025",
       x = "RMSE en log(S/ por ha) — menor es mejor", y = NULL, fill = NULL) + tema
guardar(g11, "11_comparacion_metodos.png", 9, 5)

g12 <- ggplot(filter(tabla, !is.na(tree_depth)),
              aes(tiempo_seg, rmse_cv, label = metodo)) +
  geom_point(size = 4, color = "#2a7f62") +
  geom_text(vjust = -1, size = 3.5) +
  scale_y_continuous(expand = expansion(mult = 0.2)) +
  scale_x_continuous(expand = expansion(mult = 0.15)) +
  labs(title = "Costo vs. calidad de cada búsqueda",
       x = "Tiempo de cómputo (segundos)", y = "Mejor RMSE (CV)") + tema
guardar(g12, "12_tiempo_vs_error.png")

# 8.5 Importancia de variables del mejor modelo según la prueba 2025
mejor_metodo <- tabla |> filter(!is.na(tree_depth)) |> slice_min(rmse_prueba, n = 1) |> pull(metodo)
ajuste_final <- busquedas[[mejor_metodo]]$ajuste
imp <- xgb.importance(model = extract_fit_engine(ajuste_final)) |> as_tibble() |>
  slice_max(Gain, n = 15)
g13 <- ggplot(imp, aes(Gain, reorder(Feature, Gain))) +
  geom_col(fill = "#2a7f62") +
  labs(title = "¿Qué explica la productividad agrícola en Puno?",
       subtitle = paste("Importancia (ganancia) en el modelo final —", mejor_metodo),
       x = "Importancia relativa", y = NULL) + tema
guardar(g13, "13_importancia_variables.png", 8, 6)
write_excel_csv(imp, "resultados/importancia_variables.csv")

saveRDS(ajuste_final, "resultados/modelo_final.rds")
cat("\nListo. Mejor método en prueba 2025:", mejor_metodo, "\n")