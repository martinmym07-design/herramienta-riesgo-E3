# Prompts principales (E3 Parte B) y qué verifiqué de cada respuesta

Asistente: Claude (Anthropic). Los programas de `piezas/` vienen de mis sesiones de los desafíos D4, D5 y D6 con el mismo
asistente; aquí se listan los prompts del examen.

1. **Prompt:** adjunté el enunciado, `probar_mi_E3.R`, `metricas_E3.csv`, `carteras_E3.csv` y todos los archivos de datos y
   pregunté si hacía falta algo más para el E3.
   **Respuesta:** el asistente leyó el enunciado y propuso una herramienta que ejecuta mis tres programas en una carpeta
   temporal y junta las 30 métricas.
   **Verifiqué:** que la lista de 30 nombres y su orden son los de `metricas_E3.csv`, y que los datos no se modifican.

2. **Prompt:** que construyera `herramienta_E3.R` con el contrato `Rscript herramienta_E3.R <datos> <RUT> <salida>`.
   **Verifiqué:** que corre con mi RUT y con otro RUT del archivo (cifras distintas), y que pasa las 15 revisiones de
   `probar_mi_E3.R`.

3. **Prompt:** que comprobara por separado el precio de la put y el delta.
   **Respuesta/error de la IA:** el primer recálculo del asistente dio 1,795 en vez de 2,614 porque usó la σ histórica;
   la herramienta valora con la σ GARCH del horizonte, como en el D5.
   **Verifiqué:** con la σ GARCH del horizonte la fórmula de Black–Scholes da 2,613936 y delta −0,3176912, iguales a la
   salida; la diferencia era del recálculo de la IA, no de la herramienta.

4. **Prompt:** que escribiera el memo de una página con las cifras de mi cartera.
   **Verifiqué:** que cada cifra del memo está en `resultados_E3.csv`, `riesgo.csv`, `resultados_D5.csv` o
   `resultados_D6.csv`, que el memo tiene una página y que no afirma tests que la herramienta no calcula (Kupiec y
   Christoffersen de la normal y Christoffersen de FHS figuran como no disponibles).

5. **Prompt:** que escribiera el LEEME y el guion del video.
   **Verifiqué:** que el comando del LEEME es el que ejecuté y que las limitaciones son las reales.

> Completar antes de entregar: cualquier otro prompt que usé y otra verificación o error que encontré por mi cuenta.
