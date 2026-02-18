# Punto 3 - Regresión lineal simple
# y = cnt (demanda total diaria)
# x = temp (temperatura normalizada)
# Modelo: y = beta0 + beta1 * x + e

library(readr)

day <- read_csv("day.csv", show_col_types = FALSE)

y <- day$cnt
x <- day$temp
n <- length(y)

X <- cbind(Intercepto = rep(1, n), temp = x)

head(X)

beta_hat <- solve(crossprod(X), crossprod(X, y))
beta0 <- beta_hat[1]
beta1 <- beta_hat[2]

y_hat <- as.vector(X %*% beta_hat)
e <- y - y_hat

Xe <- t(X) %*% e
cat("\n--- Verificación de ortogonalidad (X' e) ---\n")
print(round(Xe, 6))

SSE <- sum(e^2)
SST <- sum( (y - mean(y))^2 )
R2  <- 1 - SSE / SST
RMSE <- sqrt(mean(e^2))

cat("\n--- Resultados OLS ---\n")
cat("beta0 (Intercepto):", beta0, "\n")
cat("beta1 (temp):", beta1, "\n")
cat("R^2:", R2, "\n")
cat("RMSE:", RMSE, "\n")

# Gráficos
# (A) y vs x con recta ajustada
png("01_dispersion_y_vs_temp.png", width = 900, height = 600)
plot(x, y,
     main = "Demanda diaria (cnt) vs Temperatura (temp normalizada)",
     xlab = "temp (normalizada)",
     ylab = "cnt (alquileres diarios)")
abline(a = beta0, b = beta1, lwd = 2)
dev.off()

# (B) Residuos vs x
png("02_residuos_vs_temp.png", width = 900, height = 600)
plot(x, e,
     main = "Residuos vs Temperatura",
     xlab = "temp (normalizada)",
     ylab = "residuos (e)")
abline(h = 0, lwd = 2)
dev.off()

cat("beta0:", beta0, "\n")
cat("beta1:", beta1, "\n")
cat("R2:", R2, "\n")
cat("RMSE:", RMSE, "\n")

