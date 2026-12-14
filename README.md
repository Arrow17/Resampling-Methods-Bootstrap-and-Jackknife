# Métodos de remuestreo: Jackknife y Bootstrap

![R](https://img.shields.io/badge/R-4.x-276DC3?logo=r&logoColor=white)

Implementación manual y con librerías de dos métodos de remuestreo para estimar el error estándar y el sesgo de un estimador cuando su distribución muestral no se conoce analíticamente.

## Contenido

| Método | Estimador | Datos |
|---|---|---|
| Jackknife (leave-one-out) | Coeficiente de correlación muestral | 100 observaciones simuladas de una normal bivariada con ρ = 0.5 |
| Bootstrap no paramétrico | R² ajustado de una regresión lineal `mpg ~ wt + disp` | `mtcars` (1 000 remuestras) |

Para el jackknife se compara la implementación manual con `bootstrap::jackknife` y se obtiene la estimación corregida por sesgo. Para el bootstrap se construye la distribución empírica del R² ajustado y su desviación estándar.

## Qué demuestra

- Comprensión de la lógica de remuestreo más allá del uso de una librería.
- Estimación de sesgo y error estándar sin supuestos distributivos.
- Código reproducible con semilla fija.

## Ejecución

```r
install.packages(c("boot", "bootstrap"))
source("Code.R")
```

El script no necesita archivos externos: simula sus datos y usa `mtcars`. GitHub Actions lo ejecuta completo en cada cambio.

## Referencias

- Efron, B. y Tibshirani, R. (1993). *An Introduction to the Bootstrap*. Chapman & Hall.
