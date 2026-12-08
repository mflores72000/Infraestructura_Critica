# 3. Resultados

## 3.1. Auditoria de conjuntos y representacion funcional

Se evaluaron 43 senales operativas de BATADAL registradas cada hora. La unidad de analisis fue el dia completo de 24 observaciones. El conjunto dataset03 proporciono 365 dias normales, divididos cronologicamente en 255 de entrenamiento y 110 de calibracion. El conjunto dataset04 aporto 174 dias completos para aplicacion descriptiva, sin interpretar los indicadores desconocidos como casos normales. El conjunto test comprendio 87 dias completos.

Sobre entrenamiento se identificaron 28 senales continuas variables, 8 binarias variables y 7 constantes. Entre las continuas se seleccionaron 18 representaciones B-spline y 10 Fourier mediante criterios de error y GCV; las binarias se conservaron sin suavizar. Las constantes quedaron fuera de la MFPCA, sin generar una cuarta regla de alarma.

## 3.2. Componentes funcionales, estadisticos y calibracion

La MFPCA global se ajusto sobre 36 senales y 24 horas por dia (864 coordenadas ponderadas). Se conservaron 29 componentes, que explicaron el 90,0544 % de la variabilidad total de entrenamiento. La PCA convencional, basada en caracteristicas diarias, retuvo 25 componentes. Las reglas de alarma se fijaron usando exclusivamente 110 dias normales de calibracion.

En calibracion, las tres reglas individuales T2, SPE y 1-FM registraron cuatro excedencias cada una; la combinacion OR produjo ocho y Bonferroni ninguna. Estas frecuencias son descriptivas y no deben confundirse con garantias formales de tasa de falsa alarma frente a dependencia temporal.

## 3.3. Evaluacion retrospectiva diaria

Los siete intervalos oficiales de test representaron 407 horas documentadas, distribuidas en 24 dias positivos y 63 negativos. La MFPCA-SPE original obtuvo 21 verdaderos positivos, 6 falsos positivos, 3 falsos negativos y 57 verdaderos negativos. La sensibilidad fue 87,50 %, la especificidad 90,48 %, el F1 0,8235, la ROC-AUC 0,9140 y la Average Precision 0,7915.

La alarma SPE detecto al menos un dia de cada uno de los siete episodios. Esto representa cobertura de episodios, no deteccion horaria ni identificacion del instante de inicio de un ataque. T2 y la profundidad FM resultaron menos sensibles en el conjunto retrospectivo, y el score conjunto M no mejoro la matriz de confusion de SPE.

## 3.4. Referencia convencional y sensibilidad exploratoria

La PCA-SPE original genero 63 falsas alarmas entre los 63 dias negativos del test (especificidad 0 %), pese a detectar los 24 dias positivos. La auditoria de resolucion revelo que P_J280 aparece con entre seis y nueve decimales en dataset03, frente a dos decimales en test; la baja variabilidad de P_J280__minimo contribuyo al desplazamiento residual observado.

Las variantes de sensibilidad se definieron despues de examinar los resultados de test y, por ello, son exploratorias. La MFPCA con truncamiento de varianza al percentil 10 obtuvo F1 0,8400 (21 positivos detectados y 5 falsas alarmas). La PCA con desviaciones tipicas truncadas obtuvo F1 0,8333, mientras que la PCA con armonizacion de precision a dos decimales alcanzo F1 0,8696. Ninguna de estas comparaciones constituye una validacion independiente.

## 3.5. Robustez temporal exploratoria

El remuestreo circular pareado por bloques de 3, 7 y 14 dias se empleo para describir la variacion de diferencias de metricas, sin reajustar los modelos. Para bloques de siete dias, la diferencia observada de F1 entre PCA_SD10 y MFPCA_V10 fue -0,00667, con percentiles bootstrap [-0,12088; 0,09166]. El intervalo incluye cero; no se obtiene evidencia concluyente de superioridad entre estas dos variantes mediante este diagnostico.

# 4. Discusion

La representacion funcional retuvo informacion de la trayectoria intradiaria que no queda representada directamente por resúmenes convencionales. El mejor equilibrio entre deteccion y falsas alarmas de la MFPCA-SPE original, frente a la PCA-SPE original, debe interpretarse junto con la marcada sensibilidad de la PCA a la escala y la precision de ciertas variables.

El analisis de sensibilidad mostro que el comportamiento de la PCA convencional mejora sustancialmente al limitar escalas pequenas o armonizar la precision numerica. En consecuencia, los datos no respaldan una superioridad universal de la representacion funcional. La ponderacion elevada de P_J280, la estabilidad parcial de subespacios, los cambios de regimen entre periodos y el pequeno numero de episodios constituyen limitaciones relevantes.

Las etiquetas de ataque no se usaron para entrenar la MFPCA ni para calibrar umbrales; sin embargo, el conjunto test se habia consultado previamente y motivo experimentos posteriores. Por ello, los resultados deben presentarse como evaluacion retrospectiva no ciega. Los intervalos bootstrap son exploratorios y no garantizan cobertura nominal. Tampoco puede deducirse a partir de estos datos capacidad de deteccion en tiempo real, localizacion causal o generalizacion a otras redes hidraulicas.

## Nota sobre interpretacion

Las figuras de cargas muestran direcciones principales en el espacio normalizado y ponderado. No son atribuciones causales por sensor. Las siete señales constantes quedan auditadas y excluidas del detector principal. Las tablas y figuras deben cotejarse con los archivos CSV/RDS 
antes de presentar el manuscrito.
