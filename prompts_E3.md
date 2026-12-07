# Prompts principales y verificación (E3 – Parte B)

**Autor:** Vicente Parodi · RUT 21.527.326-1 · IA usada: Claude (Anthropic)

Los prompts están resumidos con mis palabras; el contenido es el que le pedí a la IA.

## Prompt 1: construir la herramienta

> "Construye en R, para usar en RStudio, la herramienta del examen E3 siguiendo todas las indicaciones del enunciado: un solo comando, las 30 métricas de `metricas_E3.csv` definidas como en los desafíos D4, D5 y D6, y que funcione con cualquier RUT de `carteras_E3.csv`. Verifica bien que las cifras estén correctas Crea una carpepta dentro de Entrega Final, en donde me digas que archivos tengo que subir."

**Respuesta de la IA:** antes de programar me pidió los enunciados del D4, D5 y D6, porque las métricas se definen "igual que en el desafío". Con eso propuso partir de las pautas comentadas del D4 y D5 y programar el D6 desde su enunciado.

**Qué verifiqué:**
- Que las 30 métricas salen en el orden de `metricas_E3.csv` y que cada una usa su archivo de parámetros: D4 con `parametros_riesgo.csv`, D5 con `parametros_D5.csv` y D6 con `parametros_D6.csv`. Los tres tienen fechas de inicio, ventanas y niveles distintos.
- Que el programa toma la cartera desde `carteras_E3.csv` con el RUT del argumento, acepte o no los puntos, y que no usa rutas fijas.

## Prompt 2: entregar el material de los desafíos

> "Te agrego los enunciados del D4, D5 y D6, las pautas comentadas del D4 y D5 y los scripts de prueba. Úsalos para definir cada métrica."

**Respuesta de la IA:** programó la pieza D6 (exceso sobre la T-bill, t clásico y Newey-West, regresión contra el mercado con errores HAC, GARCH por grilla, QLIKE fuera de muestra).

**Qué verifiqué:**
- **Trampas de la T-bill:** las fechas vienen en formato mm/dd/aaaa y desordenadas, y hay 148 filas con "." (sin dato). La IA las trata como faltantes y usa la última cotización válida anterior. Revisé que no hubiera fechas duplicadas ni tasas en otra unidad.
- **Trampa de las tasas:** la nota del proveedor dice que todas las tasas son continuas, pero la columna `convencion` dice otra cosa y hay tasas en % (4,51) mezcladas con tasas en fracción (0,045). Se usa la convención de cada fila, como en la pauta del D5.
- **Newey-West:** NW_LAGS = ⌊4(1752/100)^(2/9)⌋ = 7. Con L = 0, el t de NW dio 2,4133 y el clásico 2,4126. La razón es exactamente √(n/(n−1)), como debe ser.
- **Que el pronóstico del día t no use el retorno del día t**, ni en el GARCH, ni en RiskMetrics, ni en la varianza histórica.

## Prompt 3: verificar las cifras

(Pedido incluido en el prompt 1: "quiero que verifiques las cifras".)

**Respuesta de la IA:** hizo una segunda implementación independiente desde los enunciados (en Python, no incluida en el repositorio) y la comparó con la herramienta en R.

**Qué verifiqué:**
- Las 30 métricas coinciden entre R y Python para **mi RUT y para otro RUT** (21589005-8). La diferencia relativa máxima es 6×10⁻¹⁰.
- `probar_mi_E3.R` pasa todas las pruebas y la herramienta tarda 47 s.
- Controles del D5: la paridad put-call da ≈ 0; la binomial, Monte Carlo y Black-Scholes coinciden.

## Errores de la IA que encontré

1. **El script de comparación no generaba nada.** La primera versión mandaba el log a un archivo con `system2(..., stdout = "ruta")`. La ruta tenía un espacio ("Entrega Examen") y `system2` no la pone entre comillas, así que el comando quedaba mal armado. Lo detecté porque, después de varios minutos, no aparecía ningún archivo en la carpeta de salida. Se corrigió capturando la salida con `stdout = TRUE`.
2. **Supuesto sobre paquetes.** Para la verificación en Python, la IA quiso usar `statsmodels` para el error estándar de Newey-West, pero no estaba instalado. Además, sus opciones por defecto no son las del enunciado (el enunciado pide sin corrección por grados de libertad). Se reemplazó por la fórmula del enunciado escrita a mano.

## Archivos necesarios para completar el trabajo

- **Datos del examen** (`base_E3.zip`, sin subir al repositorio): `maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`.
- **Definiciones de las métricas:** `metricas_E3.csv` y los enunciados del Desafío 4, 5 y 6.
- **Base del código:** `pauta_desafio4_comentada.R` y `pauta_desafio5_comentada.R`.
- **Prueba del contrato:** `probar_mi_E3.R`.
