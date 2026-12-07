# Registro de prompts y verificaciones con IA — Examen Final E3 (Parte B)

**Autor:** Gonzalo Araneda Ramírez | **RUT:** 20.298.170-4

---

## Prompt 1 — Auditoría de insumos `base_E3` y chequeo de trampas (Gemini)

* **Prompt principal:** se subieron los archivos livianos de `base_E3` (`carteras_E3.csv`, `parametros_riesgo.csv`, `parametros_D5.csv`, `parametros_D6.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `tbill_3m.csv`, `maestro_emisores.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`), `metricas_E3.csv`, `probar_mi_E3.R`, mis scripts previos (`desafio4.R`, `desafio5.R`, `desafio6.R`) y las pautas comentadas de D4 y D5, solicitando auditar formatos, trampas y diferencias de parámetros antes de escribir código.
* **Qué verifiqué de la respuesta:**
  1. Confirmé la presencia de mi RUT `20298170-4` (20 emisores: 12 SCL y 8 NYC, pesos suman 1, 2 cambios de ticker y 2 quiebras en `salidas_de_bolsa.csv`).
  2. Verifiqué las trampas concretas de `base_E3`: bono `BF01` vencido antes del `2023-09-29`; 3 tasas `stale`, 3 versiones antiguas, 9 tasas en porcentaje y comentario `#` engañoso en `tasas_mercado.csv`; y `tbill_3m.csv` desordenado en formato `MM/DD/YYYY` con 148 puntos `"."`.
  3. Contrasté el cálculo independiente en Python de NSS y bonos (`R_T`, `VALOR_BONOS`, `DURACION_MOD`, `CONVEXIDAD`, `CAMBIO_SHOCK_REAL`) para tener una referencia externa antes de correr R.

---

## Prompt 2 — Integración de `herramienta_E3.R` en R base puro (Claude)

* **Prompt principal:** se entregaron únicamente mis tres scripts (`desafio4.R`, `desafio5.R`, `desafio6.R`) con la especificación cerrada de interfaz por línea de comandos (`Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>`), normalización de RUT, lector unificado en una pasada, tres funciones separadas (`calc_d4`, `calc_d5`, `calc_d6`) y contrato exacto de 30 métricas en `resultados_E3.csv` + `resumen_memo_E3.csv`, sin paquetes externos ni `setwd()`.
* **Errores/ajustes detectados y verificaciones realizadas:**
  1. **Ajuste respecto a mis versiones previas asistidas por IA:** en el código previo de `desafio5.R` generado con IA, el umbral para detectar tasas expresadas en porcentaje era `tasa > 0.5` y el criterio de desempate en la grilla NSS era `sse < best` sin tolerancia numérica; al contrastar contra `pauta_desafio5_comentada.R`, se corrigió a `tasa > 0.3` y `sse < best - 1e-18`, y se agregó el filtro `sal$idx %in% ids_con_precios` para no sumar retornos finales de emisores ausentes en precios. Además, se protegió la ejecución impidiendo que `carpeta_salida` coincida con `carpeta_datos` y normalizando el RUT para evitar fallos por puntos o espacios (en un desafío anterior la IA había mantenido un dígito errado en el encabezado del RUT y scripts que asumían `cartera.csv` en la carpeta actual).
  2. **Prueba de contrato:** ejecuté `probar_mi_E3.R` desde `repo_E3` y aprobó los 15 chequeos (`[OK]`) en 4 segundos.
  3. **Validación numérica y multi-RUT:** corrí la herramienta con `20298170-4` y con `21589005-8`, comprobando que las 24 métricas de cartera cambian y las 6 de curva/bonos/calendario quedan idénticas, y que NSS, bonos, Black-Scholes y Kupiec coinciden con el cálculo independiente en Python.

---

## Prompt 3 — Redacción y diseño de `memo_E3.pdf` en 1 página (Claude)

* **Prompt principal:** se entregaron `resultados_E3.csv` y `resumen_memo_E3.csv` con todas las cifras auditadas de mi cartera (`20298170-4`), solicitando un memorándum técnico al Comité de Inversiones en HTML imprimible a exactamente 1 página que responda las 4 preguntas del enunciado sin inventar ni redondear mal ninguna cifra.
* **Qué verifiqué de la respuesta:** auditoría cifra por cifra del PDF generado contra `resultados_E3.csv` y `resumen_memo_E3.csv`, chequeo de coherencia de las recomendaciones (VaR, cobertura put/collar, habilidad vs. suerte y limitación principal) y extensión exacta de 1 página.