# Herramienta de riesgo de cartera (FIN443, E3 Parte B)

Autor: Martín Andrés Muñoz Hernández (RUT 21688533-3), Magíster en Finanzas UAI.

## Qué preguntas responde
Dada la base de datos crudos de un mercado (acciones de Santiago y Nueva York, tasas, bonos y T-bill) y el RUT de un
estudiante, la herramienta calcula para la cartera de 20 emisores de ese RUT:

1. **Riesgo (D4):** retorno acumulado, VaR y ES histórico y normal al nivel de `parametros_riesgo.csv`, backtest
   (incumplimientos, Kupiec, Christoffersen) y beta contra el mercado. ¿Cuánto puede perder en un día y qué modelo usar?
2. **Cobertura y tasas (D5):** tasa libre de riesgo a 6 meses con curva Nelson–Siegel–Svensson, volatilidad, put
   Black–Scholes, delta, strike de la call de un collar de costo cero, y valor, duración, convexidad y shock de +100 pb de
   la cartera de bonos. ¿Cubro la cartera? ¿Cuánto pierden los bonos si suben las tasas?
3. **Habilidad o suerte (D6):** exceso de retorno sobre el T-bill con t clásico y Newey–West, alfa de mercado, GARCH(1,1)
   estimado y comparación de pronósticos de volatilidad (QLIKE). ¿Es habilidad o suerte? ¿Qué modelo pronostica mejor?

## Qué necesita
- R 4.x (probado con R 4.3.3) y el paquete `data.table` (si no está, los programas lo instalan solos desde CRAN).
- No usa otro software ni rutas fijas de ningún computador.

## Cómo se ejecuta (comando exacto)
```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```
Ejemplo: `Rscript herramienta_E3.R ../base_E3 21688533-3 salida`

- `<carpeta_datos>`: carpeta con los 13 archivos de la base del examen (no se incluyen en este repositorio):
  `maestro_emisores.csv, precios_SCL.csv, precios_NYC.csv, tipo_cambio.csv, eventos_corporativos.csv,
  salidas_de_bolsa.csv, parametros_riesgo.csv, tasas_mercado.csv, bonos_fondo.csv, parametros_D5.csv, tbill_3m.csv,
  parametros_D6.csv, carteras_E3.csv`. La herramienta **no modifica** esa carpeta: trabaja con copias en una carpeta temporal.
- `<RUT>`: con o sin puntos (por ejemplo `21688533-3`). Debe estar en `carteras_E3.csv`; si no, termina con un error claro.
- `<carpeta_salida>`: se crea si no existe.

## Qué produce
En `<carpeta_salida>`:
- `resultados_E3.csv` (`metrica,valor`): las 30 métricas de `metricas_E3.csv`, en ese orden, con punto decimal y en
  fracciones (no %).
- Salidas completas de cada desafío: `riesgo.csv`, `calidad_datos.csv`, `backtest.csv` (D4); `resultados_D5.csv`,
  `calidad_tasas.csv` (D5); `resultados_D6.csv`, `calidad_D6.csv` (D6); `cartera.csv` (la cartera usada) y los registros
  `desafio4.log`, `desafio5.log`, `desafio6.log`.

Con la base del examen tarda unos 10 segundos en un computador portátil.

## Cómo está armada
`herramienta_E3.R` copia los datos a una carpeta temporal, escribe ahí la cartera del RUT y ejecuta en orden
`piezas/desafio4.R`, `piezas/desafio5.R` y `piezas/desafio6.R` (mis programas de los desafíos, que leen los archivos crudos
y limpian: versiones repetidas, splits y dividendos, salidas de bolsa, cambios de ticker, tipo de cambio faltante, tasas en
% o fracción, plazos en días/meses/años, cotizaciones antiguas, bonos vencidos, fechas mm/dd y valores faltantes).
Luego junta las 30 métricas en `resultados_E3.csv`.

## Cómo la verifiqué
- `probar_mi_E3.R` (del profesor): pasa las 15 revisiones de formato y propiedades (ES ≥ VaR, p entre 0 y 1, delta de la
  put entre −1 y 0, duración y convexidad positivas, GARCH estacionario, MEJOR_MODELO = menor QLIKE).
- Ejecución con dos RUT distintos de `carteras_E3.csv` (el mío, 21688533-3, y 21589005-8): ambos terminan sin error y dan
  cifras distintas, es decir, la herramienta usa la cartera que se le pide.
- Recálculo independiente: con `R_T`, `Q_DIVIDENDOS` y la σ GARCH del horizonte de la salida, la fórmula de Black–Scholes
  escrita aparte da la misma put (2,613936) y el mismo delta (−0,3176912). La paridad put–call, el árbol binomial y Monte
  Carlo también coinciden con ese precio.
- Las piezas son los mismos programas que entregué en los desafíos D4, D5 y D6; no se cambió su lógica, solo se les entrega la cartera del RUT.

## Limitaciones
- Usa los parámetros que da el archivo (nivel de VaR, ventana, λ, α y β del GARCH de riesgo); no los estima con la base.
- Las reglas de limpieza son las de los enunciados de los desafíos. Un problema de datos nuevo (otra convención de tasas,
  otro formato de fecha) puede hacer que la herramienta falle o lo trate mal sin avisar.
- Solo hay una segunda implementación independiente para la put y el delta; el resto de las cifras se verificó contra
  los desafíos y con las propiedades de `probar_mi_E3.R`, que no garantizan cifras correctas.
- La curva de tasas usa pocas cotizaciones de un solo día; el VaR normal y el histórico de `resultados_E3.csv` son de
  muestra completa (no «de mañana»).
- Una cartera de 20 emisores y un solo mercado: las conclusiones de habilidad y de modelo de riesgo no se generalizan.

## Qué partes hice con IA
El código de los tres desafíos (`piezas/`) y de `herramienta_E3.R`, y el borrador de este LEEME, se escribieron con
Claude (Anthropic) a partir de mis instrucciones; los prompts principales y lo que verifiqué de cada respuesta están en
`prompts_E3.md`. Yo ejecuté los programas, revisé las cifras y entiendo el recorrido que se explica en el video.

## Datos
Los datos del curso no están en este repositorio (ver `.gitignore`).
