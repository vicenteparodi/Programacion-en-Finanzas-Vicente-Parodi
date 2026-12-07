# Herramienta de riesgo E3 (FIN443 – Programación en Finanzas, UAI)

**Autor:** Vicente Parodi · RUT 21.527.326-1

Herramienta en R que, con **un solo comando**, lee los datos crudos de un mercado (dos bolsas, tipo de cambio, eventos corporativos, salidas de bolsa, tasas y T-bill), toma la cartera de un RUT y entrega las 30 métricas del examen E3. Une en un programa las piezas del Desafío 4 (riesgo y backtest del VaR), el Desafío 5 (cobertura con opciones y riesgo de tasas) y el Desafío 6 (habilidad o suerte, y qué modelo de volatilidad pronostica mejor).

## 1. Qué preguntas responde

1. **¿Cuánto puede perder la cartera en un día?** VaR y ES histórico y normal, y backtest del VaR con Kupiec y Christoffersen (D4). También calcula la beta contra un índice de mercado equiponderado.
2. **¿Conviene cubrir la cartera?** Precio de una put europea sobre la cuota (Black-Scholes con dividendos, σ de un GARCH), su delta y el strike de la call de un collar de costo cero (D5).
3. **¿Cuánto riesgo de tasas tienen los bonos del fondo?** Curva Nelson-Siegel-Svensson, valor de la cartera de bonos, duración modificada, convexidad y el cambio real ante un alza de tasas (D5).
4. **¿El retorno es habilidad o suerte?** t clásico y t de Newey-West del exceso de retorno, y el alfa anual contra el mercado con su t de Newey-West (D6).
5. **¿Qué modelo de volatilidad pronostica mejor?** GARCH(1,1) estimado por grilla y comparación fuera de muestra (QLIKE) entre la varianza histórica, RiskMetrics y GARCH (D6).

## 2. Instalación

- R 4.x (probado con R 4.6.1 en Windows 11; también se puede correr desde RStudio).
- **No necesita paquetes**: usa solo R base (`stats` y `utils`). No hay que instalar nada más.
- `Rscript` debe estar disponible en la terminal. En Windows, si el comando `Rscript` no se reconoce, use la ruta completa, por ejemplo `"C:\Program Files\R\R-4.6.1\bin\Rscript.exe"`.

## 3. Cómo ejecutarla (comando exacto)

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo, con la base del examen descomprimida en la carpeta `base_E3`, junto al repositorio:

```
Rscript herramienta_E3.R ../base_E3 21527326-1 salida
```

- El RUT puede ir con o sin puntos (`21.527.326-1` o `21527326-1`). Funciona con **cualquier RUT** de `carteras_E3.csv`.
- Tarda menos de 1 minuto en un notebook normal: el resultado de `probar_mi_E3.R` fue 47 s.
- No usa rutas fijas, no usa `setwd()` y **no modifica la carpeta de datos**. Si la carpeta de salida no existe, la crea.

## 4. Dónde poner los datos y qué archivos produce

**Datos** (no vienen en el repositorio): descomprima `base_E3.zip` en una carpeta, por ejemplo `base_E3/`, y pase esa carpeta como `<carpeta_datos>`. Debe contener `maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`. Si los CSV quedaron dentro de una subcarpeta, la herramienta los busca sola.

**Salidas** en `<carpeta_salida>`:

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | **Las 30 métricas del examen** (`metrica,valor`, punto decimal, en fracción) |
| `riesgo_D4.csv`, `backtest_D4.csv`, `calidad_datos_D4.csv` | Salida completa del D4 (31 métricas, backtest diario, 9 indicadores de calidad) |
| `resultados_D5.csv`, `calidad_tasas_D5.csv` | Salida completa del D5 (35 métricas, 11 indicadores) |
| `resultados_D6.csv`, `calidad_D6.csv` | Salida completa del D6 (25 métricas, 4 indicadores) |

## 5. Cómo funciona (recorrido)

1. **Datos crudos → retornos.** Une las dos bolsas, cuyos formatos de número y fecha son distintos. Si un par fecha–ticker se repite, se queda con la versión más alta. Asigna cada ticker al emisor vigente en esa fecha, porque hay cambios de ticker. Elimina los precios posteriores a la salida de bolsa y aplica el `retorno_final` el día hábil siguiente. Si falta el tipo de cambio de un día, usa el último disponible. Aplica splits y dividendos. Con eso calcula el retorno total en USD de cada emisor, el de la cartera (pesos fijos) y el índice de mercado equiponderado.
2. **Riesgo (D4).** VaR y ES histórico y normal. Backtest con ventana móvil de las `ventana` pérdidas anteriores; Kupiec y Christoffersen.
3. **Cobertura y tasas (D5).** Curva NSS con las cotizaciones válidas: versión más alta, solo estado `ok`, tasas en % pasadas a fracción, plazos a años y cada tasa convertida a continua según **su propia** convención. La nota del proveedor dice que todas son continuas, y eso no es cierto. Las opciones usan retornos de precio, sin dividendos, y solo información hasta la fecha de valoración. Los bonos se valoran con la curva.
4. **Habilidad o suerte (D6).** Exceso de retorno sobre la T-bill. La T-bill trae fechas mm/dd/aaaa desordenadas y "." en los días sin dato; se usa la última cotización válida. t clásico y Newey-West (Bartlett). Regresión contra el mercado con errores de Newey-West. GARCH(1,1) por grilla de máxima verosimilitud. Validación fuera de muestra con QLIKE.

## 6. Cómo la verifiqué

- **Doble implementación.** Con ayuda de la IA se hizo una segunda versión independiente del cálculo, escrita a partir de los enunciados y no traduciendo el código R (se hizo en Python y no forma parte de este repositorio). Comparé las 30 métricas con **dos carteras distintas**: la mía y la del RUT 21589005-8. La diferencia relativa máxima fue 6×10⁻¹⁰, muy por debajo de la tolerancia de 0,01 %.
- **`probar_mi_E3.R`.** Lo corrí con mi RUT y pasó todas las pruebas: formato, 30 métricas en orden, ES ≥ VaR, p-valores en [0, 1], put con delta entre −1 y 0, collar > 100, duración y convexidad positivas, GARCH estacionario, MEJOR_MODELO = menor QLIKE. Tardó 47 s.
- **Controles internos del D5.** La paridad put-call da ≈ 0 (−3,6×10⁻¹⁵). La binomial (2,2734) y Monte Carlo (2,2853; error estándar 0,0115, a 1 error estándar) coinciden con Black-Scholes (2,2736). La aproximación duración + convexidad (−5,85 %) queda cerca del cambio real (−5,87 %).
- **Controles del D6.** NW_LAGS = ⌊4(n/100)^(2/9)⌋ = 7. El GARCH estimado tiene una log-verosimilitud mayor que los parámetros del D4 y que RiskMetrics. El RUT con puntos y sin puntos da el mismo resultado.
- **Trampas de los datos revisadas a mano:** 20.298 filas corregidas, 24 cambios de ticker, 162 días sin tipo de cambio, 1.799 filas posteriores a la salida de bolsa, 3 cotizaciones de tasas con versión antigua, 3 en estado *stale*, 9 tasas en %, 1 bono vencido y 148 días sin dato en la T-bill.

## 7. Limitaciones

- El VaR es a **un día** y supone pesos fijos con rebalanceo diario. No considera costos de transacción ni liquidez.
- El VaR normal y Black-Scholes suponen normalidad. La cartera tiene colas más pesadas: el backtest de RiskMetrics se rechaza y el ES histórico subestima levemente el riesgo (Z2 = 0,12 > 0).
- La opción es europea sobre la cuota de la cartera, con σ y q constantes hasta el vencimiento. No es un instrumento que se pueda comprar directamente: habría que replicarla o usar un índice parecido, con riesgo de base.
- La curva NSS se ajusta con pocas cotizaciones (15). Los desplazamientos de tasas son paralelos.
- El GARCH se estima en una grilla discreta (α de 0,01 a 0,30, β de 0,50 a 0,98) y con media cero. Si el óptimo cae en el borde, el verdadero máximo podría estar fuera.
- Las reglas de limpieza son las de los enunciados del D4, D5 y D6. Un archivo con un formato nuevo (otro separador u otras columnas) haría fallar la lectura.
- Monte Carlo en R y Python da números distintos con la misma semilla. Eso no afecta las 30 métricas del examen.

## 8. Qué partes hice con IA

Usé IA (Claude, de Anthropic) para:
- Reunir en un solo programa las piezas D4 y D5, tomando como base las **pautas comentadas publicadas** de esos desafíos (`pauta_desafio4_comentada.R` y `pauta_desafio5_comentada.R`). Mis versiones del D4 y D5 son distintas; la del D6 no estaba terminada.
- Programar la pieza D6 a partir del enunciado del Desafío 6 (Newey-West, GARCH por grilla, validación fuera de muestra).
- Hacer la verificación independiente de las cifras (en Python, fuera del repositorio) y redactar este LEEME.

Revisé cada pieza contra el enunciado y comparé las cifras con dos implementaciones y dos carteras. Los prompts y lo que verifiqué de cada respuesta están en `prompts_E3.md`.
