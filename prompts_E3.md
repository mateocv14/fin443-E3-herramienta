# Prompts principales y qué verifiqué · E3 Parte B

**Mateo Campos · RUT 21570546-3** · Asistente de IA: Claude (Anthropic)

Cada fila es un pedido principal a la IA y lo que comprobé yo antes de aceptar la respuesta.

## Examen E3 (lunes 7 de diciembre)

| # | Prompt (resumido o textual) | Qué verifiqué de la respuesta |
| --- | --- | --- |
| 1 | «En esta carpeta están todas las instrucciones y lo que necesitas. Resuelve todo y revisa todo al menos 3 veces antes de entregármelo. Recuerda usar rutas independientes y utiliza todo lo que has aprendido en las otras entregas.» | Que la herramienta reutilizara mis programas del D4, D5 y D6 sin cambios (D4 y D5 con puntaje 2 en las pruebas ocultas del profesor; D6 con puntaje 2 y verificado en Python) y que no usara ninguna ruta de mi computador: la corrí desde otra carpeta y con carpetas con espacios. |
| 2 | Que la herramienta tome la cartera de cualquier RUT de `carteras_E3.csv` y no modifique la carpeta de datos. | La corrí con los 60 RUT del archivo; con un RUT inexistente se detiene con un mensaje claro; la suma MD5 de los datos es igual antes y después. |
| 3 | Reimplementar las 30 métricas en Python, desde los enunciados y no traduciendo el código R, para comparar. | Las 30 métricas coinciden en las 60 carteras (diferencia relativa máxima 6,5e-10, en la convexidad). Revisé que el Python leyera las reglas del enunciado: versión más alta, ticker vigente, salidas de bolsa, tipo de cambio arrastrado, splits y dividendos. |
| 4 | Correr `probar_mi_E3.R` con mi RUT. | 15 de 15 [OK] en 9 segundos. |
| 5 | Probar con las filas de los archivos desordenadas. | Resultado idéntico byte a byte. |
| 6 | Redactar el LEEME.md, el memo y el guion del video con mis cifras. | Que cada cifra del memo y del guion saliera de `resultados_E3.csv` o de `salida/detalle/`, y que las recomendaciones fueran consistentes con el backtest. |

## Desafíos que la herramienta reutiliza

| Pieza | Prompt principal | Qué verifiqué |
| --- | --- | --- |
| D4 | Programar el lector de datos crudos con las 7 reglas del enunciado y el VaR con backtest, Kupiec y Christoffersen, solo en R base. | El retorno el día de un split (ZWGR 3:1: +2,46 % con la regla y −65,24 % sin ajustar); la ventana del VaR termina el día anterior (sin look-ahead); y una reimplementación en Python. **Error encontrado:** el índice de mercado perdía los retornos finales cuando dos emisores salían de bolsa el mismo día (`s_m[i] <- s_m[i] + ret` con índices repetidos solo aplica la última suma). El mercado daba 4,5438 en vez de 4,5321; lo corregí con `rowsum()` y `tabulate()`. |
| D5 | Ajustar la curva NSS por grilla y MCO, valorar la put con Black-Scholes, binomial y Monte Carlo, y la duración y convexidad de los bonos. | Que la nota del proveedor («todo en continua») era falsa: la columna convención lo contradecía y el error de ajuste subía 4 veces al creerle. Escalas mezcladas (4,5 y 0,045) y plazos en días, meses y años. Paridad put-call ≈ 0 y los tres métodos coinciden. |
| D6 | Newey-West a mano con pesos de Bartlett, GARCH por grilla y validación fuera de muestra con QLIKE. | Newey-West con L = 0 igual al clásico salvo 1/n; fechas de la T-bill en MM/DD/AAAA (leídas como DD/MM fallaban más de 2.000 filas); el punto «.» como faltante; DTB3 en % (usarla como fracción cambiaba el alfa a −14 %). |
