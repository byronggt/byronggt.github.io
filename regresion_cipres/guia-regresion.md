---
title: "Análisis de regresión con R"
subtitle: "Guía paso a paso con datos de ciprés"
author: "Dr. Byron González · [byrong.cc](http://byrong.cc)"
lang: es
output:
  html_document:
    toc: true
    toc_depth: 3
    toc_float:
      collapsed: false
    number_sections: true
    theme: flatly
    highlight: tango
    code_download: true
    self_contained: true
    keep_md: true
---



<details>
<summary>Contenido para la versión Markdown</summary>

1. [Introducción](#introduccion)
2. [Preparación](#preparacion)
3. [Carga y revisión de datos](#datos)
4. [Exploración gráfica](#exploracion)
5. [Regresión lineal simple](#lineal)
6. [Diagnóstico del modelo](#diagnostico)
7. [Modelo de potencia](#potencia)
8. [Modelo con diámetro y altura](#diametro-altura)
9. [Modelos polinomiales y comparación](#polinomiales)
10. [Intervalos de confianza y predicción](#intervalos)
11. [Generación y publicación del HTML](#publicacion)

</details>

<a id="introduccion"></a>

# Introducción

Esta guía reproduce y explica el análisis del script original con los datos proporcionados. Explora la relación del volumen con el diámetro y la altura, ajusta modelos y revisa sus supuestos. Los resultados y gráficos se calculan al generar el informe.

<a id="preparacion"></a>

# Preparación

Se necesita R, los paquetes `readxl`, `knitr` y `rmarkdown`, y Pandoc (incluido en muchas instalaciones de RStudio). Si faltan los paquetes, instalarlos una vez desde la consola:

```r
install.packages(c("readxl", "knitr", "rmarkdown"))
```

Coloque `cipres.co.xlsx` en la misma carpeta que esta guía. Debe contener las columnas numéricas `diametro`, `altura` y `volumen`. Use unidades consistentes; el ejemplo de predicción supone que el diámetro está expresado en centímetros.

Los bloques siguientes se ejecutan al generar el informe. También puede ejecutarlos en orden desde RStudio; para ello establezca primero el directorio de trabajo en la carpeta de la guía.

<a id="datos"></a>

# Carga y revisión de datos

Leemos la hoja de cálculo y comprobamos que existan las variables necesarias, que sean numéricas y que sus valores sean positivos y finitos. La positividad es necesaria para los modelos logarítmicos posteriores. Si una comprobación falla, corrija el archivo antes de continuar.


``` r
library(readxl)

cipres.co <- read_excel("cipres.co.xlsx")
variables <- c("diametro", "altura", "volumen")

if (!all(variables %in% names(cipres.co))) {
  stop("El archivo debe contener las columnas diametro, altura y volumen.")
}
if (!all(vapply(cipres.co[variables], is.numeric, logical(1)))) {
  stop("Las columnas diametro, altura y volumen deben ser numéricas.")
}
if (nrow(cipres.co) == 0 ||
    any(!is.finite(as.matrix(cipres.co[variables]))) ||
    any(as.matrix(cipres.co[variables]) <= 0)) {
  stop("Las variables deben contener valores positivos y finitos, sin faltantes.")
}

head(cipres.co)
```

```
## # A tibble: 6 × 3
##   diametro altura volumen
##      <dbl>  <dbl>   <dbl>
## 1     34     14.5    0.6 
## 2     24.3   13.5    0.29
## 3     37     15      0.73
## 4     33.6   14      0.56
## 5     17     12.2    0.14
## 6     38.5   16.1    0.84
```

``` r
summary(cipres.co[variables])
```

```
##     diametro         altura         volumen      
##  Min.   : 1.50   Min.   : 5.10   Min.   :0.0200  
##  1st Qu.:16.10   1st Qu.:12.00   1st Qu.:0.1300  
##  Median :23.00   Median :15.20   Median :0.3100  
##  Mean   :25.04   Mean   :15.06   Mean   :0.4468  
##  3rd Qu.:31.35   3rd Qu.:18.00   3rd Qu.:0.5900  
##  Max.   :66.00   Max.   :25.20   Max.   :3.6500
```

La tabla contiene 639 observaciones y las tres variables pasan las comprobaciones anteriores. El diámetro varía entre 1.5 y 66. Revise los rangos y posibles valores atípicos; no se eliminan observaciones automáticamente, pues cualquier corrección requiere revisar su origen.

<a id="exploracion"></a>

# Exploración gráfica

Los diagramas permiten examinar la forma, la dispersión y posibles observaciones inusuales antes de ajustar modelos.


``` r
plot(volumen ~ diametro, data = cipres.co,
     xlab = "Diámetro", ylab = "Volumen")
```

<img src="guia-regresion_files/figure-html/exploracion-1.png" alt="" style="display: block; margin: auto;" />

``` r
plot(volumen ~ altura, data = cipres.co,
     xlab = "Altura", ylab = "Volumen")
```

<img src="guia-regresion_files/figure-html/exploracion-2.png" alt="" style="display: block; margin: auto;" />

En los datos proporcionados, la relación entre diámetro y volumen presenta curvatura y la dispersión del volumen aumenta en diámetros mayores. Esto sugiere que una recta en la escala original podría no describir bien toda la relación.

<a id="lineal"></a>

# Regresión lineal simple

El modelo expresa el volumen como una función lineal del diámetro: volumen = intercepto + pendiente × diámetro + error. La pendiente representa el cambio esperado en el volumen medio por cada unidad adicional de diámetro, dentro del rango observado.


``` r
regsimple <- lm(volumen ~ diametro, data = cipres.co)
summary(regsimple)
```

```
## 
## Call:
## lm(formula = volumen ~ diametro, data = cipres.co)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -0.70403 -0.09415  0.00156  0.07140  1.61294 
## 
## Coefficients:
##               Estimate Std. Error t value Pr(>|t|)    
## (Intercept) -0.5255431  0.0173331  -30.32   <2e-16 ***
## diametro     0.0388274  0.0006335   61.29   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.1765 on 637 degrees of freedom
## Multiple R-squared:  0.855,	Adjusted R-squared:  0.8548 
## F-statistic:  3756 on 1 and 637 DF,  p-value: < 2.2e-16
```

``` r
cipres.co$pred <- fitted(regsimple)
cipres.co$res <- residuals(regsimple)
head(cipres.co)
```

```
## # A tibble: 6 × 5
##   diametro altura volumen  pred      res
##      <dbl>  <dbl>   <dbl> <dbl>    <dbl>
## 1     34     14.5    0.6  0.795 -0.195  
## 2     24.3   13.5    0.29 0.418 -0.128  
## 3     37     15      0.73 0.911 -0.181  
## 4     33.6   14      0.56 0.779 -0.219  
## 5     17     12.2    0.14 0.135  0.00548
## 6     38.5   16.1    0.84 0.969 -0.129
```

``` r
plot(volumen ~ diametro, data = cipres.co,
     xlab = "Diámetro", ylab = "Volumen")
abline(regsimple, col = "blue", lwd = 2)
```

<img src="guia-regresion_files/figure-html/regresion-lineal-1.png" alt="" style="display: block; margin: auto;" />

El modelo estimado es volumen = -0.5255 + 0.0388 × diámetro. Su R² es 0.855: el modelo explica esa proporción de la variación observada del volumen en la escala original. Un R² alto por sí solo no demuestra que el modelo sea apropiado. El intercepto negativo no debe interpretarse como un volumen real para diámetros fuera del rango observado.

<a id="diagnostico"></a>

# Diagnóstico del modelo

El gráfico de residuos frente a valores ajustados ayuda a detectar curvatura o cambios en la dispersión. El gráfico Q-Q permite examinar la distribución de los residuos. La independencia depende también de cómo se obtuvieron los datos y no puede establecerse solo con estos gráficos.

La prueba de Shapiro-Wilk complementa el gráfico Q-Q; su valor p no prueba por sí solo la normalidad. R la admite entre 3 y 5000 residuos y necesita que no sean todos idénticos.


``` r
revisar_modelo <- function(modelo) {
  plot(modelo, which = 1:2)
  residuos <- residuals(modelo)
  if (length(residuos) >= 3 && length(residuos) <= 5000 &&
      all(is.finite(residuos)) && length(unique(residuos)) > 1) {
    print(shapiro.test(residuos))
  } else {
    message("No se aplicó Shapiro-Wilk: revise el número y la variación de los residuos.")
  }
}

revisar_modelo(regsimple)
```

<img src="guia-regresion_files/figure-html/diagnostico-lineal-1.png" alt="" style="display: block; margin: auto;" /><img src="guia-regresion_files/figure-html/diagnostico-lineal-2.png" alt="" style="display: block; margin: auto;" />

```
## 
## 	Shapiro-Wilk normality test
## 
## data:  residuos
## W = 0.84543, p-value < 2.2e-16
```

Los diagnósticos de los modelos transformados se interpretan en la escala logarítmica de la respuesta.

Para el modelo lineal, el gráfico de residuos muestra curvatura y mayor dispersión para valores ajustados altos. El valor p de Shapiro-Wilk es <2e-16, menor que 0.05. Hay evidencia contra la normalidad de los residuos; estos problemas obligan a interpretar con cautela los intervalos del modelo.

<a id="potencia"></a>

# Modelo de potencia

Al ajustar `log(volumen)` frente a `log(diametro)` se obtiene un modelo lineal en escala logarítmica. Al volver a la escala original, la curva tiene la forma volumen = a × diámetro^b, donde `a` es el exponencial del intercepto y `b` es la pendiente. R utiliza el logaritmo natural.


``` r
plot(log(volumen) ~ log(diametro), data = cipres.co,
     xlab = "Logaritmo del diámetro", ylab = "Logaritmo del volumen")
reg <- lm(log(volumen) ~ log(diametro), data = cipres.co)
summary(reg)
```

```
## 
## Call:
## lm(formula = log(volumen) ~ log(diametro), data = cipres.co)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -0.92812 -0.16682  0.01657  0.17028  2.94208 
## 
## Coefficients:
##               Estimate Std. Error t value Pr(>|t|)    
## (Intercept)   -7.69002    0.07443 -103.31   <2e-16 ***
## log(diametro)  2.06162    0.02358   87.43   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.2661 on 637 degrees of freedom
## Multiple R-squared:  0.9231,	Adjusted R-squared:  0.923 
## F-statistic:  7645 on 1 and 637 DF,  p-value: < 2.2e-16
```

``` r
abline(reg, col = "red", lwd = 2)
```

<img src="guia-regresion_files/figure-html/modelo-potencia-1.png" alt="" style="display: block; margin: auto;" />

``` r
revisar_modelo(reg)
```

<img src="guia-regresion_files/figure-html/modelo-potencia-2.png" alt="" style="display: block; margin: auto;" /><img src="guia-regresion_files/figure-html/modelo-potencia-3.png" alt="" style="display: block; margin: auto;" />

```
## 
## 	Shapiro-Wilk normality test
## 
## data:  residuos
## W = 0.86828, p-value < 2.2e-16
```

``` r
a <- exp(coef(reg)[1])
b <- coef(reg)[2]
a
```

```
## (Intercept) 
##  0.00045737
```

``` r
b
```

```
## log(diametro) 
##       2.06162
```

``` r
plot(volumen ~ diametro, data = cipres.co,
     xlab = "Diámetro", ylab = "Volumen")
curve(a * x^b, add = TRUE, col = "blue", lwd = 2)
```

<img src="guia-regresion_files/figure-html/modelo-potencia-4.png" alt="" style="display: block; margin: auto;" />

La curva retrotransformada representa la predicción en la escala original sin corrección de sesgo; bajo errores normales en escala logarítmica corresponde a la mediana condicional, no necesariamente a la media.

Con estos datos, la curva estimada es volumen = 0.00045737 × diámetro^2.0616 y el R² en escala logarítmica es 0.923. La prueba de Shapiro-Wilk arroja un valor p de <2e-16, lo que indica evidencia contra la normalidad de sus residuos.

<a id="diametro-altura"></a>

# Modelo con diámetro y altura

El producto diámetro² × altura combina las dos mediciones en un solo predictor. Se ajusta el logaritmo del volumen frente al logaritmo de ese producto; no es un modelo con dos coeficientes independientes para diámetro y altura.


``` r
reg1 <- lm(log(volumen) ~ log(diametro^2 * altura), data = cipres.co)
summary(reg1)
```

```
## 
## Call:
## lm(formula = log(volumen) ~ log(diametro^2 * altura), data = cipres.co)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -0.09501 -0.04582 -0.01813  0.02601  2.76303 
## 
## Coefficients:
##                           Estimate Std. Error t value Pr(>|t|)    
## (Intercept)              -9.156367   0.041849  -218.8   <2e-16 ***
## log(diametro^2 * altura)  0.886563   0.004658   190.3   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.1261 on 637 degrees of freedom
## Multiple R-squared:  0.9827,	Adjusted R-squared:  0.9827 
## F-statistic: 3.623e+04 on 1 and 637 DF,  p-value: < 2.2e-16
```

``` r
revisar_modelo(reg1)
```

<img src="guia-regresion_files/figure-html/modelo-diametro-altura-1.png" alt="" style="display: block; margin: auto;" /><img src="guia-regresion_files/figure-html/modelo-diametro-altura-2.png" alt="" style="display: block; margin: auto;" />

```
## 
## 	Shapiro-Wilk normality test
## 
## data:  residuos
## W = 0.31021, p-value < 2.2e-16
```

``` r
plot(log(volumen) ~ log(diametro^2 * altura), data = cipres.co,
     xlab = "Logaritmo de diámetro² × altura",
     ylab = "Logaritmo del volumen")
abline(reg1, col = "red", lwd = 2)
```

<img src="guia-regresion_files/figure-html/modelo-diametro-altura-3.png" alt="" style="display: block; margin: auto;" />

El R² de este modelo en escala logarítmica es 0.983. Su valor p de Shapiro-Wilk es <2e-16, por lo que un buen ajuste global no elimina la necesidad de examinar los residuos y los posibles valores atípicos.

<a id="polinomiales"></a>

# Modelos polinomiales y comparación

Estos modelos agregan términos cuadrático y cúbico del logaritmo del diámetro. `I()` indica que las potencias deben evaluarse aritméticamente dentro de la fórmula de R.


``` r
reg2 <- lm(log(volumen) ~ log(diametro) + I(log(diametro)^2),
           data = cipres.co)
reg3 <- lm(log(volumen) ~ log(diametro) + I(log(diametro)^2) +
             I(log(diametro)^3), data = cipres.co)

summary(reg2)
```

```
## 
## Call:
## lm(formula = log(volumen) ~ log(diametro) + I(log(diametro)^2), 
##     data = cipres.co)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -0.98611 -0.15200  0.00638  0.18439  0.75317 
## 
## Coefficients:
##                    Estimate Std. Error t value Pr(>|t|)    
## (Intercept)        -4.75390    0.24015 -19.795   <2e-16 ***
## log(diametro)       0.08720    0.15660   0.557    0.578    
## I(log(diametro)^2)  0.32453    0.02551  12.724   <2e-16 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.2378 on 636 degrees of freedom
## Multiple R-squared:  0.9387,	Adjusted R-squared:  0.9385 
## F-statistic:  4869 on 2 and 636 DF,  p-value: < 2.2e-16
```

``` r
revisar_modelo(reg2)
```

<img src="guia-regresion_files/figure-html/modelos-polinomiales-1.png" alt="" style="display: block; margin: auto;" /><img src="guia-regresion_files/figure-html/modelos-polinomiales-2.png" alt="" style="display: block; margin: auto;" />

```
## 
## 	Shapiro-Wilk normality test
## 
## data:  residuos
## W = 0.98135, p-value = 2.856e-07
```

``` r
summary(reg3)
```

```
## 
## Call:
## lm(formula = log(volumen) ~ log(diametro) + I(log(diametro)^2) + 
##     I(log(diametro)^3), data = cipres.co)
## 
## Residuals:
##      Min       1Q   Median       3Q      Max 
## -0.95341 -0.14320  0.00886  0.17674  0.57783 
## 
## Coefficients:
##                    Estimate Std. Error t value Pr(>|t|)    
## (Intercept)        -2.86312    0.34052  -8.408 2.74e-16 ***
## log(diametro)      -2.62873    0.39037  -6.734 3.70e-11 ***
## I(log(diametro)^2)  1.46511    0.15329   9.558  < 2e-16 ***
## I(log(diametro)^3) -0.14741    0.01956  -7.537 1.66e-13 ***
## ---
## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
## 
## Residual standard error: 0.228 on 635 degrees of freedom
## Multiple R-squared:  0.9437,	Adjusted R-squared:  0.9435 
## F-statistic:  3550 on 3 and 635 DF,  p-value: < 2.2e-16
```

``` r
revisar_modelo(reg3)
```

<img src="guia-regresion_files/figure-html/modelos-polinomiales-3.png" alt="" style="display: block; margin: auto;" /><img src="guia-regresion_files/figure-html/modelos-polinomiales-4.png" alt="" style="display: block; margin: auto;" />

```
## 
## 	Shapiro-Wilk normality test
## 
## data:  residuos
## W = 0.978, p-value = 3.295e-08
```

``` r
AIC(reg2, reg3)
```

```
##      df       AIC
## reg2  4 -17.47634
## reg3  5 -70.22960
```

Entre modelos ajustados a las mismas observaciones y a la misma respuesta, un AIC menor indica mejor equilibrio relativo entre ajuste y complejidad. Aquí, el AIC del modelo cuadrático es -17.48 y el del cúbico es -70.23: el cúbico es menor por 52.75 unidades. Esto favorece al cúbico entre estos dos modelos, pero no garantiza que sus supuestos se cumplan. Los valores p de Shapiro-Wilk son 2.86e-07 y 3.3e-08, respectivamente; ambos indican evidencia contra la normalidad de los residuos. Considere también los gráficos y la parsimonia. No compare directamente el AIC de `regsimple`, cuya respuesta está en otra escala, con los de estos modelos.

Para visualizar el modelo cúbico, se predice dentro del rango observado y se vuelve a la escala original. Las mismas cautelas sobre la retrotransformación se aplican aquí.


``` r
plot(volumen ~ diametro, data = cipres.co, log = "xy",
     xlab = "Diámetro", ylab = "Volumen")
D <- exp(seq(log(min(cipres.co$diametro)),
             log(max(cipres.co$diametro)), length.out = 100))
volumen_estimado <- exp(predict(reg3, newdata = data.frame(diametro = D)))
lines(D, volumen_estimado, col = "red", lwd = 2)
```

<img src="guia-regresion_files/figure-html/grafico-polinomial-1.png" alt="" style="display: block; margin: auto;" />

<a id="intervalos"></a>

# Intervalos de confianza y predicción

Con el modelo lineal simple, el intervalo de confianza describe la incertidumbre sobre el volumen medio para un diámetro dado. El intervalo de predicción describe la incertidumbre para una nueva observación individual y suele ser más amplio.


``` r
nuevo_arbol <- data.frame(diametro = 20.8)
predict(regsimple, newdata = nuevo_arbol,
        interval = "confidence", level = 0.95)
```

```
##         fit       lwr       upr
## 1 0.2820658 0.2673745 0.2967571
```

``` r
predict(regsimple, newdata = nuevo_arbol,
        interval = "prediction", level = 0.95)
```

```
##         fit         lwr       upr
## 1 0.2820658 -0.06482704 0.6289587
```

El ejemplo supone diámetro en centímetros y está dentro del rango observado. La predicción puntual es 0.282; el límite inferior del intervalo de predicción es -0.065. Un volumen negativo no es físicamente interpretable: junto con el diagnóstico de residuos, esto advierte que el intervalo lineal debe usarse con cautela. Extrapolar fuera del rango observado también puede producir resultados poco fiables.

<a id="publicacion"></a>

# Generación y publicación del HTML

Desde R, con el directorio de trabajo en la carpeta de la guía, ejecute:

```r
rmarkdown::render("guia-regresion.Rmd", encoding = "UTF-8")
```

Se generan `guia-regresion.md`, `guia-regresion.html` y una carpeta de imágenes utilizada por el Markdown. Conserve esa carpeta junto al Markdown para que se vean sus gráficos.

El HTML es autocontenido y puede subirse a un repositorio o publicarse mediante GitHub Pages. Para que sea la página principal del sitio, puede renombrarse a `index.html` antes de subirlo.
