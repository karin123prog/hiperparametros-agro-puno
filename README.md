# Búsqueda de hiperparámetros: productividad agrícola en Puno (ENAHO 2022–2025)

**Curso:** Ciencia de Datos — FINESI, UNA Puno (2026-II)
**Tema asignado:** Semana 2 — Búsqueda de hiperparámetros
**Autora:** Tania Karin Butrón Maquera (230072)

## Problema

En Puno la mayoría de familias agricultoras produce en chacras pequeñas, con poco riego y poca asistencia técnica. Este proyecto busca **predecir la productividad agrícola de cada productor (soles de cosecha por hectárea cultivada)** y entender qué factores la elevan, comparando métodos de **búsqueda de hiperparámetros** para elegir el mejor modelo.

## Datos

- Fuente: **Encuesta Nacional de Hogares (ENAHO), INEI**, años 2022–2025, metodología actualizada.
- Portal: https://proyectos.inei.gob.pe/microdatos/ → *Consulta por Encuestas* → "Condiciones de Vida y Pobreza – ENAHO" → periodo "Anual (Ene-Dic)".
- Módulos usados (formato SPSS): **1, 2, 3, 22, 25 y 34**.
- Unidad de análisis: productor agrícola de Puno (ubigeo 21). Se trabaja con la **muestra** de la ENAHO; las estadísticas descriptivas usan el factor de expansión.

## Estructura

```
datos/<año>/modulo_X/   microdatos originales (no se suben: ver instrucciones)
scripts/                código en R, numerado en el orden de ejecución
datos_procesados/       base final lista para modelar
figs/                   gráficos
resultados/             tablas de resultados
```

## Reproducción

*(En construcción.)*
