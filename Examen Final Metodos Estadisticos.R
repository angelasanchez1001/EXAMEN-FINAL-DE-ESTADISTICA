# PREGUNTA 1: REGRESION LINEAL SIMPLE

intercepto <- 318.77
pendiente <- 1.94

modelo <- function(x) {
  intercepto + pendiente * x
}

prediccion_12 <- modelo(12)
prediccion_12

prediccion_30 <- modelo(30)
prediccion_30



r <- 0.782

r^2


media <- 39.13
limite_inferior <- 36.37
limite_superior <- 41.88


media

limite_superior - limite_inferior



media_moderada <- 34.49
media_alta <- 43.76

diferencia <- media_moderada - media_alta
diferencia



medias <- c(
  Convencional = 0,
  Neuromotor = 6.02,
  Combinado = 26.79
)

medias


p_neuro <- 0.071
p_combinado <- 0.001

p_neuro
p_combinado



combinado <- 65.66 - 44.30
convencional <- 30.65 - 25.73

combinado
convencional



coef_univariable <- 1.94
coef_ajustado <- 1.61

diferencia_coef <- coef_univariable - coef_ajustado

coef_univariable
coef_ajustado
diferencia_coef



beta <- 0.526

OR <- exp(beta)

OR

probabilidad <- 0.603

probabilidad



beta <- 1.347

exp(beta)



razon_tasas <- 0.575

disminucion <- (1 - razon_tasas) * 100

disminucion




tab <- matrix(
  c(36, 24, 24, 36),
  nrow = 2,
  byrow = TRUE
)

chisq.test(tab, correct = FALSE)


(60 * 60) / 120


dispersion_centro1 <- 0.936
dispersion_centro2 <- 3.8

dispersion_centro1
dispersion_centro2



rho <- -0.890

rho


tau <- 0.698

tau



dias <- c(2, 4, 5, 7, 8, 10)
evento <- c(1, 0, 1, 1, 0, 1)

mini <- data.frame(dias, evento)

km0 <- survival::survfit(
  survival::Surv(dias, evento) ~ 1,
  data = mini
)

summary(km0)



chi <- 15.03
gl <- 2
valor_p <- "<0.001"

chi
gl
valor_p




HR <- 2.10

# Intervalo de confianza
IC_inferior <- 1.35
IC_superior <- 3.26

HR
IC_inferior
IC_superior

# Codigo correcto del evento
# survival::Surv(dias, evento)



tipo_tarea <- "Supervisado"

variables_elegibles <- c(
  "edad",
  "fuerza0",
  "dolor0"
)

variables_no_elegibles <- c(
  "dolor6"
)

tipo_tarea
variables_elegibles
variables_no_elegibles


PC1 <- 71.65
PC2 <- 13.59
PC3 <- 9.47
PC4 <- 5.29

acumulada_2 <- PC1 + PC2
acumulada_3 <- PC1 + PC2 + PC3
acumulada_4 <- PC1 + PC2 + PC3 + PC4

acumulada_2
acumulada_3
acumulada_4

perfil1 <- c(
  fuerza = 0.90,
  velocidad = 0.98,
  levantarse = -0.98,
  equilibrio = 0.87
)

perfil2 <- c(
  fuerza = -0.08,
  velocidad = -0.22,
  levantarse = 0.31,
  equilibrio = -0.25
)

perfil3 <- c(
  fuerza = -1.39,
  velocidad = -1.23,
  levantarse = 1.00,
  equilibrio = -0.95
)

perfil1
perfil2
perfil3



total <- 180
perdidos <- 27

porcentaje <- perdidos / total * 100

porcentaje




Q <- c(2.0, 2.4, 2.2)
U <- c(0.16, 0.16, 0.16)

m <- length(Q)

Qbar <- mean(Q)
Ubar <- mean(U)

B <- sum((Q - Qbar)^2) / (m - 1)

T <- Ubar + (1 + 1/m) * B

EE <- sqrt(T)

Qbar
Ubar
B
T
EE


