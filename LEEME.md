# Herramienta de riesgo E3 · FIN443 Programación en Finanzas

**Autor:** Mateo Campos · RUT 21570546-3 · UAI, Magíster en Finanzas 2026

Una herramienta que, con **un solo comando**, toma los datos crudos de dos bolsas y una cartera de 20 emisores (la de cualquier RUT de `carteras_E3.csv`) y entrega las 30 cifras que necesita un comité de inversiones.

## 1. Qué preguntas responde

| Pregunta del comité | Pieza | Métricas |
| --- | --- | --- |
| ¿Cuánto puede perder la cartera en un día, y qué modelo de VaR resiste el backtest? | Desafío 4 | N_DIAS, RET_ACUM, VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, BT_INCUMPL_HIST, KUPIEC_PVALOR, CHRIST_PVALOR_CC, BETA_MERCADO |
| ¿Cuánto cuesta proteger las acciones (put o collar) y cuánto pierden los bonos si suben las tasas? | Desafío 5 | R_T, Q_DIVIDENDOS, SIGMA_HIST, BS_PUT, PUT_DELTA, COLLAR_K_CALL, VALOR_BONOS, DURACION_MOD, CONVEXIDAD, CAMBIO_SHOCK_REAL |
| ¿El retorno es habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor fuera de muestra? | Desafío 6 | T_CLASICO, T_NW, ALFA_ANUAL, T_ALFA_NW, GARCH_ALFA, GARCH_BETA, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO |

El recorrido es: **datos crudos → retornos → riesgo → cobertura y tasas → habilidad**.

## 2. Qué necesita instalar

- **R 4.x** (https://cran.r-project.org). Nada más: la herramienta usa **solo R base**, sin paquetes.
- Que el comando `Rscript` funcione en la terminal. En Windows, si dice que no lo reconoce, use la ruta completa, por ejemplo `"C:\Program Files\R\R-4.4.1\bin\Rscript.exe"` en lugar de `Rscript`.

## 3. Dónde poner los datos

Descomprima `base_E3.zip` **dentro de la carpeta del repositorio**, en una carpeta llamada `base_E3`, de modo que quede así:

```
herramienta_E3.R
codigo/desafio4.R
codigo/desafio5.R
codigo/desafio6.R
base_E3/          <- los 13 archivos CSV de base_E3.zip
```

Los datos del curso **no están en el repositorio** (`.gitignore` los excluye).

## 4. El comando

Abra una terminal en la carpeta del repositorio y ejecute:

```
Rscript herramienta_E3.R base_E3 21570546-3 salida
```

- Primer argumento: la carpeta de datos (puede ser cualquier otra ruta, también con espacios si va entre comillas).
- Segundo argumento: el RUT. Para otra cartera basta cambiarlo (por ejemplo `21364991-4`); se acepta con o sin puntos.
- Tercer argumento: la carpeta de salida (se crea si no existe).

Tarda menos de un minuto (unos 10 segundos en mi prueba).

## 5. Qué produce

| Archivo | Contenido |
| --- | --- |
| `salida/resultados_E3.csv` | Las 30 métricas (`metrica,valor`), en el orden de `metricas_E3.csv`, con punto decimal y en fracciones (no %) |
| `salida/detalle/riesgo.csv`, `calidad_datos.csv`, `backtest.csv` | Salida completa del desafío 4: 31 métricas, 9 indicadores de calidad de datos y el backtest día a día |
| `salida/detalle/resultados_D5.csv`, `calidad_tasas.csv` | Salida completa del desafío 5: 35 métricas y 11 indicadores |
| `salida/detalle/resultados_D6.csv`, `calidad_D6.csv` | Salida completa del desafío 6: 25 métricas y 4 indicadores |
| `salida/detalle/cartera.csv` y `*_log.txt` | La cartera usada y lo que imprimió cada pieza |

## 6. Cómo funciona por dentro

1. Lee `carteras_E3.csv` y toma los 20 emisores del RUT.
2. Copia las bases a una **carpeta temporal** y escribe ahí `cartera.csv`. La carpeta de datos nunca se modifica.
3. Ejecuta mis programas del D4, D5 y D6 (`codigo/`), cada uno en su propio proceso de R. Son los mismos que entregué en los desafíos, sin cambios. El D4 y el D5 obtuvieron puntaje 2 con los datos ocultos del profesor; el D6 obtuvo 2 y además lo verifiqué contra una reimplementación en Python.
4. Junta las 30 métricas en `resultados_E3.csv` y copia las salidas completas a `salida/detalle/`.

Las reglas de los datos (versiones corregidas, cambios de ticker, salidas de bolsa, tipo de cambio, splits y dividendos, tasas en distintas escalas y convenciones, fechas de la tasa del Tesoro en formato MM/DD/AAAA y con puntos como dato faltante) están implementadas y comentadas en cada programa de `codigo/`.

## 7. Cómo la verifiqué

1. **Reimplementación independiente en Python** (`verificacion/verificar_E3.py`), escrita desde los enunciados del D4, D5 y D6 y no traduciendo el código R. Con **las 60 carteras** de `carteras_E3.csv`, las **30 métricas coinciden en todas**: la mayor diferencia relativa es 6,5e-10 (la convexidad, que usa una diferencia numérica con h = 1 pb).
2. **`probar_mi_E3.R` del profesor:** 15 de 15 pruebas [OK] (contrato, formato, ES ≥ VaR, p-valores entre 0 y 1, delta de la put entre −1 y 0, GARCH estacionario, MEJOR_MODELO = menor QLIKE) en 9 segundos.
3. **Robustez:** el mismo resultado, idéntico byte a byte, (a) con el RUT escrito con puntos, (b) con carpetas de datos y de salida con espacios en el nombre, (c) llamándola desde otra carpeta y (d) con las filas de precios, eventos, maestro, tipo de cambio, T-bill y bonos desordenadas. La suma MD5 de los datos es la misma antes y después de correrla.
4. **Errores controlados:** un RUT que no existe, un archivo que falta o un número de argumentos distinto de 3 detienen la herramienta con un mensaje claro.
5. **Coherencia financiera:** paridad put-call ≈ 0 (3,6e-15), la binomial a 0,0002 de Black-Scholes y Monte Carlo a 1,0 error estándar, la convexidad corrige la duración en la dirección correcta, y ES ≥ VaR.

Para repetir la verificación en Python (requiere numpy, pandas y scipy):

```
python verificacion/verificar_E3.py base_E3 21570546-3 verificacion_py.csv
```

## 8. Limitaciones

- Los parámetros del GARCH del D4 y del D5 vienen dados en los archivos de parámetros, no se estiman. Con mi cartera, el GARCH estimado en el D6 cae en el borde de la grilla (α = 0,01, β = 0,50): la grilla corta el máximo y la volatilidad casi no se agrupa.
- El índice de mercado es equiponderado con todos los emisores (regla del D4). Contra un índice ponderado por tamaño, la beta y el alfa serían otros.
- La curva se ajusta con 15 cotizaciones y supone movimientos paralelos para la duración.
- La herramienta supone los nombres y formatos de archivo del curso. Un formato nuevo (otro separador u otra columna) requiere ajustar el lector.
- Monte Carlo usa la semilla del archivo de parámetros; con Python el número sería otro, aunque cerca de Black-Scholes.

## 9. Qué partes hice con IA

Usé Claude (Anthropic) como asistente de programación en todos los desafíos y en este examen. Los prompts principales y lo que verifiqué de cada respuesta están en `prompts_E3.md`. En resumen:

- **Con IA:** el primer borrador del código de cada desafío (D4, D5 y D6), la herramienta que los une, la reimplementación en Python para verificar y la redacción de este LEEME y del memo.
- **Lo que hice yo:** especificar cada regla antes de pedir código, revisar los datos crudos, comprobar cada regla con ejemplos concretos de mi cartera, comparar contra la reimplementación independiente y decidir las recomendaciones del memo.
- **Un error de la IA que encontré:** en el D4, el índice de mercado sumaba los retornos finales de las salidas de bolsa con `s_m[i] <- s_m[i] + ret`. Cuando dos emisores salían el mismo día, R solo aplicaba la última suma: se perdían 21 retornos en 21 días. Lo detectó la reimplementación en Python (4,5438 contra 4,5321) y lo corregí con `rowsum()` y `tabulate()`, que acumulan los repetidos.
