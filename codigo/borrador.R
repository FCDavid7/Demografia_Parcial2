# borrador

library(survival)

source("ste.r") 

# paramteros
N_SIM <- 10000
set.seed(2025)

# ----------------------------------------------------------------------------
# 1. CARGA DE DATOS (Origen: Lab Clase 10/11 - Lectura y Limpieza)
# ----------------------------------------------------------------------------

# --- A) MORTALIDAD (Deaths_1x1.txt) ---
# Leemos archivo HMD. skip=2 salta encabezados.
mx_data <- read.csv(file.path("datos","Mx_1x1.txt"),
                    sep = "", skip = 1, header = T) 


# Limpieza del intervalo abierto "110+" (Origen: Clase 19 - Proyecciones)
# Se cambia a número para poder calcular H(t) hasta el final.
mx_data$Age[mx_data$Age == "110+"] <- "110" 

# Filtrado: Año 2015 y Columna "Female" (Estándar para fecundidad/mortalidad conjunta)
mort <- mx_data[mx_data$Year == 2015, c("Age", "Female")]
names(mort) <- c("edad", "h") # Renombramos a 'h' (hazard rate)

# --- B) FECUNDIDAD (USAmi.txt - HFD) ---
fx_data <- read.table(file.path("datos", "USAmi.txt"), 
                      header = T, skip = 2, stringsAsFactors = F, na.strings = ".") 

# Limpieza del intervalo abierto "50+"
fx_data$Age <- as.character(fx_data$Age)
fx_data$Age[fx_data$Age == "55+"] <- "55" 
fx_data$Age[fx_data$Age == "12-"] <- "12"
# Selección de tasas del Primer Hijo ("m1x")
fert <- fx_data[fx_data$Year == 2015, c("Age", "m1x")] 

# Conversión a numérico (se generan NAs en edades con riesgo nulo)
fert$Age <- as.numeric(fert$Age)
fert$m1x <- as.numeric(fert$m1x)

# IMPORTANTE: Reemplazar NA con 0 (Riesgo Nulo) para simulación.
fert$m1x[is.na(fert$m1x)] <- 0 

names(fert) <- c("edad", "h")

# ----------------------------------------------------------------------------
# 2. SIMULACIÓN (Origen: Lab Clase 14/15/16 - Ejecución de ste)
# ----------------------------------------------------------------------------
cat("Simulando...\n")

# --- Evento Muerte ---
# Llamamos a ste(). Haz=T devuelve también el riesgo acumulado H para validar luego.
sim_muerte <- ste(n = N_SIM, edades = mort$edad, lambda = mort$h, Haz = TRUE)
eventos_muerte <- sim_muerte[[1]] < Inf# Vector de 10.000 tiempos simulados
H_muerte <- sim_muerte[[2]]       # Vector de Riesgo Acumulado Teórico


# --- Evento Primer Hijo ---
sim_hijo <- ste(n = N_SIM, edades = fert$edad, lambda = fert$h, Haz = TRUE)
eventos_hijo <- sim_hijo[[1]] < Inf
H_hijo <- sim_hijo[[2]]
# ----------------------------------------------------------------------------
# 3. GRAFICAR TASAS Y COMPARACIÓN (Punto 2 y 4)
# Origen: Lab Clase 13 (survfit) y Lab Clase 15 (Validación gráfica)
# ----------------------------------------------------------------------------
par(mfrow=c(2,2), mar=c(4, 4, 3, 1)) # Panel de 4 gráficos

# --- GRÁFICO 1: Tasas de Mortalidad (Input) ---
plot(mort$edad, mort$h, type="l", col="red", lwd=2, log="y",
     main="1. Tasas Mortalidad (Mx)", xlab="Edad", ylab="log(h)")
grid()

# --- GRÁFICO 2: Tasas de Fecundidad (Input) ---
plot(fert$edad, fert$h, type="l", col="blue", lwd=2,
     main="2. Tasas Fecundidad (m1x)", xlab="Edad", ylab="h")
grid()

# --- GRÁFICO 3: Validación Mortalidad (Output) ---
# Kaplan-Meier de datos simulados
plot(survfit(Surv(sim_muerte[[1]], eventos_muerte) ~ 1), xlab = "t", ylab = "S(t)")
lines(0:(length(H_muerte)-1), exp(-H_muerte), lwd = 3, col = 2, lty = 2)
legend("bottomleft", c("Simulado", "Teórico"), col=c("gray","red"), lty=c(1,2), cex=0.7)

# Superposición Teórica S(t) = exp(-H(t))
# Corrección de longitud: Eje X de 0 a 111 para coincidir con H
lines(0:(length(H_muerte)-1), exp(-H_muerte), lwd = 3, col = 2, lty = 2)
legend("bottomleft", c("Simulado", "Teórico"), col=c("gray","red"), lty=c(1,2), cex=0.7)



# --- GRÁFICO 4: Validación Fecundidad (Output) ---
# Kaplan-Meier de datos simulados
plot(survfit(Surv(sim_hijo[[1]], eventos_hijo) ~ 1), xlab = "t", ylab = "S(t)")
# Superposición Teórica
# Se añade S=1 para las edades previas al inicio de la tabla de fecundidad
S_hijo_teorica <- c(rep(1, min(fert$edad)), exp(-H_hijo))
lines(0:(length(S_hijo_teorica)-1), S_hijo_teorica, col="blue", lwd=2, lty=2)
legend("bottomleft", c("Simulado", "Teórico"), col=c("gray","blue"), lty=c(1,2), cex=0.7)

par(mfrow=c(1,1)) # Resetear
