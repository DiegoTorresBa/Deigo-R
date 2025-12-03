# final.R - Proyecto American Options 
# Métodos: Árbol Binomial, Longstaff–Schwartz, KKT Neural Network

rm(list = ls())
options(scipen = 8)
set.seed(413226)

if (!requireNamespace("nnet", quietly = TRUE)) install.packages("nnet")
library(nnet)

# 0. PARÁMETROS DEL PDF -------------------------------------------------------

## EJERCICIO 1: Put americano
S0_1    <- 450
K_1     <- 400
r_1     <- 0.04
sigma_1 <- 0.20
T_1     <- 1
M_1     <- 12

## EJERCICIO 2: Strangle spread
S0_2    <- 100
r_2     <- 0.05
sigma_2 <- 0.50
T_2     <- 1
M_2     <- 12

K1_2 <- 50
K2_2 <- 90
K3_2 <- 110
K4_2 <- 150

## Simulaciones
n_LS_1  <- 10000
n_KKT_1 <- 2000
n_LS_2  <- 10000
n_KKT_2 <- 2000
n_rep   <- 100


# 1. SIMULADOR GBM -----------------------------------------------------------

simulate_gbm <- function(S0, r, sigma, T, M, npaths) {
  dt <- T / M
  X  <- matrix(0, npaths, M + 1)
  X[,1] <- S0
  for (t in 1:M) {
    Z <- rnorm(npaths)
    X[,t+1] <- X[,t] * exp((r - 0.5*sigma^2)*dt + sigma*sqrt(dt)*Z)
  }
  X
}

payoff_put  <- function(S, K) pmax(K - S, 0)
payoff_call <- function(S, K) pmax(S - K, 0)



# 2. ÁRBOL BINOMIAL AMERICANO (HECHO A MANO) ---------------------------------

binomial_american <- function(S0, K, r, sigma, T, N, type = "put") {
  dt <- T/N
  u  <- exp(sigma*sqrt(dt))
  d  <- 1/u
  p  <- (exp(r*dt)-d)/(u-d)
  disc <- exp(-r*dt)
  
  V <- numeric(N+1)
  for (j in 0:N) {
    S_j <- S0 * u^j * d^(N-j)
    V[j+1] <- if (type=="put") max(K - S_j, 0) else max(S_j - K, 0)
  }
  
  for (t in N:1) {
    for (j in 1:t) {
      S_jt <- S0 * u^(j-1) * d^(t-j)
      continuation <- disc*(p*V[j+1] + (1-p)*V[j])
      exercise <- if (type=="put") max(K-S_jt,0) else max(S_jt-K,0)
      V[j] <- max(continuation, exercise)
    }
  }
  V[1]
}

# 2.b GRÁFICA DEL ÁRBOL BINOMIAL (no afecta resultados) ----------------------

plot_binomial_tree <- function(S0, sigma, T, N_show = 3, K = NULL) {
  dt <- T / N_show
  u  <- exp(sigma * sqrt(dt))
  d  <- 1 / u
  
  prices <- matrix(NA, nrow = N_show + 1, ncol = N_show + 1)
  prices[1,1] <- S0
  
  for (j in 2:(N_show + 1)) {
    for (k in 0:(j-1)) {
      prices[k+1, j] <- S0 * u^((j-1-k)) * d^k
    }
  }
  
  x_coords <- rep(0:N_show, each = N_show + 1)
  y_coords <- as.vector(prices)
  valid    <- which(!is.na(y_coords))
  x_coords <- x_coords[valid]
  y_coords <- y_coords[valid]
  
  plot(x_coords, y_coords,
       xlab = "Time step",
       ylab = "Stock price",
       main = paste("Recombining binomial tree with", N_show, "steps"),
       pch  = 19)
  
  for (j in 0:(N_show-1)) {
    for (k in 0:j) {
      x0 <- j
      y0 <- S0 * u^(j-k) * d^k
      
      x1 <- j + 1
      y1 <- S0 * u^((j+1)-k) * d^k
      
      x2 <- j + 1
      y2 <- S0 * u^(j-k) * d^(k+1)
      
      segments(x0, y0, x1, y1)
      segments(x0, y0, x2, y2)
    }
  }
  
  if (!is.null(K)) abline(h = K, col = "red", lty = 2)
}



# 3. LONGSTAFF–SCHWARTZ ------------------------------------------------------

LS_price_american <- function(S0, K, r, sigma, T, M, npaths,
                              type = "put",
                              do_plots = FALSE) {
  
  dt <- T / M
  X  <- simulate_gbm(S0, r, sigma, T, M, npaths)
  h_fun <- if (type=="put") payoff_put else payoff_call
  
  cashflow      <- h_fun(X[, M+1], K)
  exercise_time <- rep(M, npaths)
  
  plot_times <- c(1,2,3,4)
  
  if (do_plots) par(mfrow=c(2,2))
  
  for (t in (M-1):1) {
    alive <- which(exercise_time > t)
    if (length(alive)==0) next
    
    S_t <- X[alive, t+1]
    h_t <- h_fun(S_t,K)
    
    Y_t <- cashflow[alive] * exp(-r*dt*(exercise_time[alive] - t))
    
    ITM <- which(h_t>0)
    
    if (length(ITM)>=5) {
      df <- data.frame(
        y  = Y_t[ITM],
        x  = S_t[ITM],
        x2 = S_t[ITM]^2,
        x3 = S_t[ITM]^3
      )
      fit <- lm(y ~ x+x2+x3, data=df)
      
      pred <- predict(fit,
                      newdata=data.frame(x=S_t,x2=S_t^2,x3=S_t^3))
      pred[pred<0] <- 0
    } else {
      pred <- Y_t
    }
    
    if (do_plots && (t %in% plot_times)) {
      ord <- order(S_t)
      plot(S_t,Y_t,pch=1,col="black",
           main=paste("Ajuste LS, t =",t),
           xlab="Precio del activo",
           ylab="Valor presente de ganancia futura")
      lines(S_t[ord], pred[ord], col="magenta", lwd=3)
    }
    
    ex_now <- which(h_t>=pred & h_t>0)
    if (length(ex_now)>0) {
      idx <- alive[ex_now]
      cashflow[idx] <- h_t[ex_now]
      exercise_time[idx] <- t
    }
  }
  
  mean(cashflow * exp(-r*dt*exercise_time))
}


# 4. KKT (NN) CON GRÁFICAS ----------------------------------------------------

KKT_price_american <- function(S0, K, r, sigma, T, M, npaths,
                               type="put",
                               hidden_size=16,
                               decay=1e-3,
                               maxit=400,
                               do_plots=FALSE) {
  
  dt <- T / M
  X  <- simulate_gbm(S0,r,sigma,T,M,npaths)
  h_fun <- if (type=="put") payoff_put else payoff_call
  
  cashflow      <- h_fun(X[, M+1], K)
  exercise_time <- rep(M, npaths)
  
  plot_times <- c(1,2,3,4)
  
  if (do_plots) par(mfrow=c(2,2))
  
  for (t in (M-1):1) {
    
    alive <- which(exercise_time>t)
    if (length(alive)==0) next
    
    S_t <- X[alive,t+1]
    h_t <- h_fun(S_t,K)
    Y_t <- cashflow[alive]*exp(-r*dt*(exercise_time[alive]-t))
    
    if (length(S_t)<30 || sum(Y_t>0)<10) {
      cont <- Y_t
    } else {
      mu <- mean(S_t); sdv <- sd(S_t)
      z <- (S_t-mu)/sdv
      
      nn <- nnet(x=as.matrix(z),
                 y=Y_t,
                 size=hidden_size,
                 linout=TRUE,
                 decay=decay,
                 maxit=maxit,
                 trace=FALSE)
      
      z_all <- (S_t - mu)/sdv
      cont <- as.numeric(predict(nn, as.matrix(z_all)))
      cont[cont<0] <- 0
    }
    
    if (do_plots && (t %in% plot_times)) {
      ord <- order(S_t)
      plot(S_t, Y_t, pch=1, col="black",
           main=paste("Ajuste FFNN, t =",t,", M =",hidden_size),
           xlab="Precio del activo",
           ylab="Valor presente de ganancia futura")
      lines(S_t[ord],cont[ord],col="magenta",lwd=3)
    }
    
    ex_now <- which(h_t>=cont & h_t>0)
    if (length(ex_now)>0) {
      idx <- alive[ex_now]
      cashflow[idx]      <- h_t[ex_now]
      exercise_time[idx] <- t
    }
  }
  
  mean(cashflow * exp(-r*dt*exercise_time))
}


# EJERCICIO 1 -----------------------------------------------------------------

cat("\n\n===== EJERCICIO 1: PUT AMERICANO ======\n")

cat("Precio árbol binomial:\n")
tree_put_1 <- binomial_american(S0_1,K_1,r_1,sigma_1,T_1,10000,"put")
print(tree_put_1)

# 50 trayectorias
X_paths_1 <- simulate_gbm(S0_1,r_1,sigma_1,T_1,M_1,50)
matplot(0:M_1, t(X_paths_1), type="l", lty=1,
        main="Trayectorias GBM Ejercicio 1",
        xlab="Tiempo", ylab="Precio")
abline(h=K_1,lty=2,col="red")

# LS repeticiones
cat("\nCorriendo LS...\n")
put_LS <- numeric(n_rep)
for (k in 1:n_rep) {
  put_LS[k] <- LS_price_american(S0_1,K_1,r_1,sigma_1,T_1,M_1,n_LS_1,"put")
  if (k%%10==0) cat("LS rep",k,"=",put_LS[k],"\n")
}

# KKT repeticiones
cat("\nCorriendo KKT...\n")
put_KKT <- numeric(n_rep)
for (k in 1:n_rep) {
  put_KKT[k] <- KKT_price_american(S0_1,K_1,r_1,sigma_1,T_1,M_1,n_KKT_1,
                                   type="put",hidden_size=16)
  if (k%%10==0) cat("KKT rep",k,"=",put_KKT[k],"\n")
}

cat("\nResumen Ejercicio 1:\n")
cat(" Árbol =",tree_put_1,"\n")
cat(" LS    media =",mean(put_LS)," sd =",sd(put_LS),"\n")
cat(" KKT   media =",mean(put_KKT)," sd =",sd(put_KKT),"\n")

boxplot(put_LS,put_KKT,names=c("LS","KKT"),
        main="Ejercicio 1 - Put Americano",
        ylab="Precio")
abline(h=tree_put_1,lty=2)


# EJERCICIO 2 -----------------------------------------------------------------

cat("\n\n==== EJERCICIO 2: STRANGLE SPREAD ======\n")

tree_P1 <- binomial_american(S0_2,K1_2,r_2,sigma_2,T_2,10000,"put")
tree_P2 <- binomial_american(S0_2,K2_2,r_2,sigma_2,T_2,10000,"put")
tree_C3 <- binomial_american(S0_2,K3_2,r_2,sigma_2,T_2,10000,"call")
tree_C4 <- binomial_american(S0_2,K4_2,r_2,sigma_2,T_2,10000,"call")

tree_str <- tree_P1 - tree_P2 + tree_C3 - tree_C4
cat("Precio strangle (árbol) =", tree_str,"\n")

# Trayectorias
X_paths_2 <- simulate_gbm(S0_2,r_2,sigma_2,T_2,M_2,50)
matplot(0:M_2, t(X_paths_2), type="l", lty=1,
        main="Trayectorias GBM Ejercicio 2",
        xlab="Tiempo", ylab="Precio")
abline(h=K2_2,col="blue",lty=2)
abline(h=K3_2,col="red",lty=2)

# LS repetición
cat("\nCorriendo LS para strangle...\n")
str_LS <- numeric(n_rep)
for (k in 1:n_rep) {
  P1 <- LS_price_american(S0_2,K1_2,r_2,sigma_2,T_2,M_2,n_LS_2,"put")
  P2 <- LS_price_american(S0_2,K2_2,r_2,sigma_2,T_2,M_2,n_LS_2,"put")
  C3 <- LS_price_american(S0_2,K3_2,r_2,sigma_2,T_2,M_2,n_LS_2,"call")
  C4 <- LS_price_american(S0_2,K4_2,r_2,sigma_2,T_2,M_2,n_LS_2,"call")
  
  str_LS[k] <- P1 - P2 + C3 - C4
  if (k%%10==0) cat("LS rep",k,"=",str_LS[k],"\n")
}

# KKT 
cat("\nCorriendo KKT para strangle...\n")
str_KKT <- numeric(n_rep)
for (k in 1:n_rep) {
  P1 <- KKT_price_american(S0_2,K1_2,r_2,sigma_2,T_2,M_2,n_KKT_2,"put")
  P2 <- KKT_price_american(S0_2,K2_2,r_2,sigma_2,T_2,M_2,n_KKT_2,"put")
  C3 <- KKT_price_american(S0_2,K3_2,r_2,sigma_2,T_2,M_2,n_KKT_2,"call")
  C4 <- KKT_price_american(S0_2,K4_2,r_2,sigma_2,T_2,M_2,n_KKT_2,"call")
  
  str_KKT[k] <- P1 - P2 + C3 - C4
  if (k%%10==0) cat("KKT rep",k,"=",str_KKT[k],"\n")
}

cat("\nResumen Ejercicio 2:\n")
cat(" Árbol =",tree_str,"\n")
cat(" LS  media =",mean(str_LS)," sd =",sd(str_LS),"\n")
cat(" KKT media =",mean(str_KKT)," sd =",sd(str_KKT),"\n")

boxplot(str_LS,str_KKT,names=c("LS","KKT"),
        main="Ejercicio 2 - Strangle Spread",
        ylab="Precio")
abline(h=tree_str,lty=2)



# EXTRA: GRÁFICAS DETALLADAS (NO CAMBIAN RESULTADOS) -------------------------

# Árbol binomial tipo figura 1 (usa parámetros del Ejercicio 1)
plot_binomial_tree(S0_1, sigma_1, T_1, N_show = 3, K = K_1)

# Ajustes LS tipo figura 3 (Ejercicio 1)
LS_price_american(S0_1, K_1, r_1, sigma_1, T_1, M_1, n_LS_1,
                  type = "put", do_plots = TRUE)

# Ajustes KKT/FFNN tipo figura 4 (Ejercicio 1)
KKT_price_american(S0_1, K_1, r_1, sigma_1, T_1, M_1, n_KKT_1,
                   type = "put", hidden_size = 16, do_plots = TRUE)
