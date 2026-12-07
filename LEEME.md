# Herramienta de Riesgo, Cobertura y Desempeño — Examen Final E3 (Parte B)

**Autor:** Gonzalo Araneda Ramírez  
**RUT:** 20.298.170-4  
**Curso:** Programación en Finanzas (FIN443) — Magíster en Finanzas, Universidad Adolfo Ibáñez (2026)

---

## 1. Qué preguntas responde esta herramienta

A partir de datos crudos de mercado (dos bolsas en monedas distintas, eventos corporativos, salidas de bolsa, tasas del Tesoro, bonos del fondo y letras del Tesoro) y la cartera asociada a cualquier RUT en `carteras_E3.csv`, la herramienta responde en una sola ejecución:

1. **Riesgo diario y backtest (Módulo D4):** cuánto puede perder la cartera en un día en USD (VaR y Expected Shortfall histórico y normal), cuántos incumplimientos acumula en ventana móvil, si aprueba los tests de cobertura incondicional (Kupiec) y condicional (Christoffersen), y cuál es su beta frente al mercado equiponderado.
2. **Cobertura con opciones y riesgo de tasas (Módulo D5):** cuál es la tasa libre de riesgo continua al plazo de la cobertura (curva Nelson-Siegel-Svensson), el precio y sensibilidad de una put protectora europea (Black-Scholes, validada con Binomial CRR y Monte Carlo antitético), el *strike* de la call de un collar de costo cero, y el valor, duración modificada, convexidad y pérdida exacta de la cartera de bonos ante un alza paralela de tasas.
3. **Habilidad vs. suerte y pronóstico de volatilidad (Módulo D6):** si el retorno en exceso es estadísticamente significativo con errores clásicos y Newey-West, si existe alfa estadísticamente distinto de cero sobre el mercado, cuáles son los parámetros óptimos de un GARCH(1,1) estimado por máxima verosimilitud en grilla, y qué modelo de volatilidad (Histórico móvil, EWMA o GARCH) pronostica mejor fuera de muestra según QLIKE.

---

## 2. Requisitos e instalación

* **R (versión 4.x recomendada)** con `Rscript` disponible en el `PATH` del sistema.
* **Paquetes externos requeridos: ninguno.** Todo el código está escrito en **R base puro** (cero llamadas a `library()` o `require()`), por lo que no requiere instalar dependencias.

---

## 3. Dónde poner los datos y cómo ejecutar

Por política del curso, **los datos no están incluidos en este repositorio**. Descomprima `base_E3.zip` en una carpeta externa al repositorio (por ejemplo, `../base_E3` al lado de la carpeta del repositorio).

Desde la carpeta del repositorio donde se encuentra `herramienta_E3.R`, ejecute un único comando:

    Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>

**Ejemplo reproducible con la cartera del autor:**

    Rscript herramienta_E3.R ../base_E3 20298170-4 ../salida_E3

**Ejemplo con otro RUT del archivo (sin modificar el código):**

    Rscript herramienta_E3.R ../base_E3 21589005-8 ../salida_otro_RUT

* El argumento `<RUT>` funciona con o sin puntos y sin importar mayúsculas en el dígito verificador (`20298170-4` o `20.298.170-4`).
* La herramienta **nunca modifica** `<carpeta_datos>` y crea `<carpeta_salida>` automáticamente si no existe.
* Tiempo de ejecución típico con `base_E3`: ~4 segundos.

### Archivos que produce en `<carpeta_salida>`

1. **`resultados_E3.csv`:** tabla `metrica,valor` con exactamente las 30 métricas del contrato (`metricas_E3.csv`), en orden, con punto decimal y en fracciones.
2. **`resumen_memo_E3.csv`:** métricas complementarias de diagnóstico y apoyo al Comité de Inversiones (backtest completo de Normal, RiskMetrics, GARCH y FHS; griegas y validación binomial/Monte Carlo de la put; diagnóstico de tasas, bonos vencidos y calidad de datos).

---

## 4. Cómo se verificó la herramienta

1. **Contrato automático (`probar_mi_E3.R`):** ejecutado sobre carpeta de salida limpia; aprobó los 15 chequeos (`[OK]`) en 4 segundos.
2. **Prueba con dos RUTs distintos (`20298170-4` y `21589005-8`):** se verificó que las 24 métricas dependientes de la cartera cambian coherentemente entre ambos portafolios, mientras las 6 métricas independientes de las acciones (`N_DIAS`, `R_T`, `VALOR_BONOS`, `DURACION_MOD`, `CONVEXIDAD`, `CAMBIO_SHOCK_REAL`) permanecen idénticas al décimo decimal.
3. **Recálculo independiente en Python:** se recalcularon desde cero la curva NSS (`R_T = 0,04895606`), la valoración y sensibilidades de los 6 bonos vigentes (`VALOR_BONOS = 65,71386393`, `DURACION_MOD = 6,18665090`, `CONVEXIDAD = 66,90664194`, `CAMBIO_SHOCK_REAL = -0,05867281`), las opciones Black-Scholes (`BS_PUT`, `PUT_DELTA`, `COLLAR_K_CALL`) y el test de Kupiec (`0,58948013`), coincidiendo con la salida de R con error relativo menor a 1e-7.
4. **Consistencia interna en opciones:** la put Black-Scholes (`2,1854`) coincide con el árbol binomial CRR de 500 pasos (`2,1856`) y Monte Carlo antitético de 100.000 trayectorias (`2,1971`, error estándar `0,0113`), y la paridad put-call se cumple a precisión de máquina (`-3,55e-15`).

---

## 5. Limitaciones conocidas

* **Sin costos de transacción ni rebalanceo dinámico:** los pesos de la cartera de acciones se mantienen fijos diariamente y no se modelan comisiones, *bid-ask spreads*, impuestos ni impacto de mercado en la cartera ni en la cobertura con opciones.
* **Supuestos paramétricos:** el VaR/ES normal y la valoración Black-Scholes asumen retornos normales/lognormales y volatilidad constante durante el horizonte de la opción, subestimando colas pesadas y *volatility skew* (en esta cartera `ES_HIST = 2,19%` supera a `ES_NORMAL = 2,04%`).
* **Grilla acotada en GARCH(1,1):** la estimación por máxima verosimilitud busca en alfa en [0,01; 0,30] y beta en [0,50; 0,98]; para el RUT `20298170-4`, el óptimo cae en el borde inferior (`0,01` y `0,50`), reflejando baja persistencia de volatilidad en la muestra de estimación (con dos saltos aislados por quiebra).
* **Shock paralelo único en renta fija:** el análisis de bonos evalúa solo desplazamientos paralelos de la curva NSS (+100 pb), sin modelar cambios de pendiente, curvatura ni riesgo de crédito.

---

## 6. Uso de IA y origen del código

La herramienta integra mis propios scripts desarrollados previamente en el curso (`desafio4.R`, `desafio5.R` y `desafio6.R`), contrastados contra las pautas comentadas publicadas de D4 y D5 para garantizar exactitud dentro de la tolerancia de 0,01%. Se utilizó IA (Gemini para auditoría de datos, diseño de especificaciones y verificación independiente en Python; Claude para la integración modular del script en R base y maquetación del memorándum). El detalle de los prompts y verificaciones se documenta en `prompts_E3.md`.