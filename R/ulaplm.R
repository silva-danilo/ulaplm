
# packs
library(lamW)
library(MASS)
library(Matrix)
library(splines)
library(glmnet)
library(viridis)

# cdf
pUL <- function(q, mu){
  p <- numeric(length(q))
  p <- 1-((1-mu*q)/(1-q))*exp(-q*(1-mu)/(mu*(1-q)))
  p[q<=0] <- 0; p[q>=1] <- 1
  p
}

# quantile
qUL <- function(p, mu){
  n <- length(p)
  q <- numeric(n)
  for(i in 1:n){
    f <- function(q) pUL(q, mu=mu[i]) - p[i]
    q[i] <- uniroot(f, c(0,1), f.upper=1)$root
  }
  q
}

# random generate
rUL <- function(n, mu) qUL(runif(n), mu)

# inverse link
inv_link <- function(eta){ 
  # return
  thresh <- -log(.Machine$double.eps)
  eta <- pmin(thresh, pmax(eta, -thresh))
  1 / (1 + exp(-eta))
}

# generate dataset
gen_data <- function(n, R){
  # 1. covariates
  set.seed(1234)
  x1 <- rbinom(n, 1, 0.5)
  x2 <- runif(n, -1, 1)
  X <- model.matrix(~ 1 + x1 + x2)
  dat <- list(X=X)
  
  # 2. t1 and f1
  t1 <- runif(n, -5, 0)
  f1 <- cos(0.5 * pi * t1)
  f1 <- f1 - mean(f1)
  dat$t1 <- t1
  dat$f1 <- f1
  
  # 2. t2 and f2
  t2 <- runif(n, 0, 3)
  f2 <- (-t2^3 + exp(t2)/4)/5
  f2 <- f2 - mean(f2)
  dat$t2 <- t2
  dat$f2 <- f2
  
  # 3. mu
  beta_true <- c(-0.5, 1, 0.5)
  eta <- X %*% beta_true + f1 + f2
  mu <- inv_link(eta)
  dat$mu <- as.numeric(mu)
  dat
  
  # 4. b-spline B1
  k1 <- 8
  knots <- seq(min(dat$t1), max(dat$t1), length.out=k1+2)
  knots <- knots[-c(1, k1 + 2)]
  knots <- c(rep(min(dat$t1), 4), knots, rep(max(dat$t1), 4))
  B1 <- splineDesign(dat$t1, knots=knots, ord=4, outer.ok=T)
  B1 <- scale(B1, scale=F)
  B1 <- B1[,-ncol(B1)]
  dat$B1 <- B1
  
  # 4. b-spline B2
  k2 <- 8
  knots <- seq(min(dat$t2), max(dat$t2), length.out=k2+2)
  knots <- knots[-c(1, k2 + 2)]
  knots <- c(rep(min(dat$t2), 4), knots, rep(max(dat$t2), 4))
  B2 <- splineDesign(dat$t2, knots=knots, ord=4, outer.ok=T)
  B2 <- scale(B2, scale=F)
  B2 <- B2[,-ncol(B2)]
  dat$B2 <- B2
  
  # 5. penalty matrix
  M1 <- get_penalty(ncol(B1))
  M2 <- get_penalty(ncol(B2))
  dat$M1 <- M1
  dat$M2 <- M2
  
  # 6. random y
  for(r in 1:R){
    # rUL
    set.seed(r)
    yr <- rUL(n, mu)
    dat[[paste0("y", r)]] <- yr
  }
  dat
}

# dmu/deta 
dmu_deta <- function(mu) mu * (1-mu)

# d2mu/deta2 
d2mu_deta2 <- function(mu) dmu_deta(mu) * (1-2*mu)

# score
dell_dmu <- function(mu, y) -2/(1-mu) - 1/mu + y/(mu^2*(1-y))
                           
# score second
d2ell_dmu2 <- function(mu, y) -2/((1-mu)^2) + 1/(mu^2) -2*y/(mu^3*(1-y))
                           
# first weight
get_W1 <- function(mu, y) as.vector(dell_dmu(mu, y) * dmu_deta(mu))

# second weight
get_W2 <- function(mu, y){
  term1 <- d2ell_dmu2(mu, y) * (dmu_deta(mu)^2)
  term2 <- dell_dmu(mu, y) * d2mu_deta2(mu)
  as.vector(-(term1 + term2))
}

# third weight (response perturbation)
get_W3 <- function(mu, y) as.vector((1-mu) / (mu*(1-y)^2))

# penalty matrix (reparam) 
get_penalty <- function(k) {
  D <- diff(diag(k+1), differences = 2)
  D <- D[,-(k+1)]
  t(D) %*% D
}

# info_matrix
get_info <- function(N, mu, y, M){
  # information
  I_full <- t(N) %*% (get_W2(mu, y) * N) + M
  I_full
}

# update theta
update_theta <- function(theta_old, N, y, M){
  # mu
  mu <- inv_link(N%*%theta_old)
  
  # score (gradient)
  U_full <- t(N) %*% get_W1(mu, y) - M %*% theta_old
  
  # observed Information 
  I_mat <- get_info(N, mu, y, M)
  
  # inverse
  L <- chol(I_mat)
  b <- forwardsolve(t(L), U_full)
  theta_new <- backsolve(L, b) + theta_old
  theta_new
}

# update alpha
update_alpha <- function(theta_new, N, y, M, M_list, alpha_old, gama_pos){
  # mu
  mu <- inv_link(N%*%theta_new)
  
  # observed Information 
  I_mat <- get_info(N, mu, y, M)
  
  # alpha new
  r <- length(M_list)
  alpha_new <- alpha_old
  for(j in 1:r){
    # prep
    ini_j <- gama_pos$ini[j]
    fin_j <- gama_pos$fin[j]
    Mbig_j <- matrix(0, ncol(N), ncol(N))
    Mbig_j[ini_j:fin_j, ini_j:fin_j] <- M_list[[j]]
    
    # prep 
    tr1 <- sum(diag(ginv(as.matrix(M))%*%Mbig_j))
    tr2 <- sum(diag(solve(I_mat, Mbig_j)))
    
    # update
    gama_j <- theta_new[ini_j:fin_j]
    alpha_new[j] <- alpha_new[j] / t(gama_j) %*% M_list[[j]] %*% gama_j 
    alpha_new[j] <- (tr1 - tr2)*alpha_new[j]
  }
  alpha_new
}

# fit 
fit_ulaplm <- function(X, B_list, y, M_list){
  # initial alpha
  p <- ncol(X)
  r <- length(B_list)
  alpha_old <- runif(r, 1, 1000)
  
  # compute N 
  N <- X
  theta_ini <- 1
  theta_fin <- p
  for(j in 1:r){
    N <- cbind(N, B_list[[j]])
    theta_ini <- c(theta_ini, tail(theta_fin,1)+1)
    theta_fin <- c(theta_fin, tail(theta_fin,1)+ncol(B_list[[j]]))
  }
  gama_pos <- list(ini=theta_ini[-1], fin=theta_fin[-1])
  
  # initial theta
  theta_old <- coef(glmnet(N[,-1], inv_link(y), alpha=0, lambda=10))
  theta_old <- as.vector(theta_old)
  
  # fit
  sair <- 0; i <- 0
  while(sair==0){
    # compute M_alpha
    M <- diag(p)*0
    for(j in 1:r) M <- bdiag(M, alpha_old[j]*M_list[[j]])
    
    # update theta
    theta_new <- update_theta(theta_old, N, y, M)
    dif <- mean(abs((theta_new-theta_old)/theta_old))
    dif <- round(dif, 4)
    
    # update alpha
    alpha_new <- update_alpha(theta_new, N, y, M, 
                              M_list, alpha_old, gama_pos)
    
    # check
    if(dif < 1e-3) sair <- 1 
    if(sair == 0) alpha_old <- alpha_new
    theta_old <- theta_new
    i <- i+1
  }
  
  # final
  cat("\r", "Iteration:", i, "-", "The metric is:", dif, "\n")
  fit <- list()
  fit$theta <- theta_old
  fit$mu <- inv_link(N%*%fit$theta)
  fit$y <- y
  fit$N <- N
  fit$alpha <- alpha_old
  
  # edf + vcov
  vcov <- qr.solve(qr(get_info(N, fit$mu, y, M)))
  fit$vcov <- vcov
  H <- vcov %*% t(N) %*% (get_W2(fit$mu, y) * N)
  fit$edf <- diag(H)
  
  # sep coefs 
  fit$beta <- fit$theta[1:p]
  r <- length(M_list)
  for(j in 1:r){
    # fj
    ini_j <- gama_pos$ini[j]
    fin_j <- gama_pos$fin[j]
    fj <- B_list[[j]] %*% fit$theta[ini_j:fin_j]
    fit[[paste0("f", j)]] <- fj
    
    # fj_upp + fj_low
    fj_vcov <- vcov[ini_j:fin_j, ini_j:fin_j] 
    fj_vcov <- B_list[[j]] %*% fj_vcov %*% t(B_list[[j]])
    fit[[paste0("f", j, "_upp")]] <- fj + qnorm(0.975)*sqrt((diag(fj_vcov)))
    fit[[paste0("f", j, "_low")]] <- fj - qnorm(0.975)*sqrt((diag(fj_vcov)))
  }
  fit
}

# residual plot
res_ulaplm <- function(fit){
  # quantile residual
  rq <- qnorm(pUL(fit$y, fit$mu))
  
  # rq vs mu
  par(mar=c(4.5,5,1,1), mfrow=c(1,3), pch=19, cex.lab=1.8, cex.axis=1.5)
  plot(rq~fit$mu, xlab="fitted value", ylab="quantile residual")
  lines(smooth.spline(y=rq, fit$mu, df=4), lwd=2)
  
  # # y vs mu 
  # plot(fit$y~fit$mu, xlab="fitted value", ylab="response")
  # abline(b=1, a=0, lwd=2)
  
  # rq qqplot
  qqnorm(rq, xlab="theoretical quantile", ylab="quantile residual", main="")
  abline(b=1, a=0, lwd=2, lty=2)
  
  # rq wormplot 
  rq_theor <- qnorm(ppoints(length(rq)))  
  rq_cent <- sort(rq) - rq_theor
  p <- pnorm(rq_theor)
  se <- (1/dnorm(rq_theor)) * sqrt(p*(1-p)/length(rq))
  conf_upp <- qnorm(0.975)*se
  conf_low <- qnorm(0.025)*se
  plot(rq_cent~rq_theor, xlab="theoretical quantile",
       ylab="centered quantile residual", ylim=c(-1,1))
  lines(smooth.spline(y=rq_cent, rq_theor, df=4), lwd=2)
  lines(conf_upp~rq_theor, lwd=2, lty=2)
  lines(conf_low~rq_theor, lwd=2, lty=2)
}

# local influence
Bi_ulaplm <- function(fit, m=rep(0,2)){
  # cw perturbation
  Delta_cw <- t(fit$N * get_W1(fit$mu, fit$y)) 
  B_cw <- t(Delta_cw) %*% fit$vcov %*% Delta_cw
  Bi_cw <- diag(B_cw)/sqrt(sum(diag(B_cw%*%B_cw)))
  
  # rp perturbation
  Delta_rp <- t(fit$N * get_W3(fit$mu, fit$y)) 
  B_rp <- t(Delta_rp) %*% fit$vcov %*% Delta_rp
  Bi_rp <- diag(B_rp)/sqrt(sum(diag(B_rp%*%B_rp)))
  measu <- list(Bi_cw=Bi_cw, Bi_rp=Bi_rp)
  
  # prep plot
  labs <- c(expression("B"["i"] ~ ": case-weight perturbation"),
            expression("B"["i"] ~ ": response perturbation"))
  par(mar=c(4.5,5,1,1), mfrow=c(1,2), pch=19, cex.lab=1.3, cex.axis=1)
  
  # plot
  n <- nrow(fit$N)
  for(i in 1:2){
    cut <- mean(measu[[i]]) + 2*sd(measu[[i]])
    plot(measu[[i]], x=1:n, ylab=labs[i], xlab="index")
    abline(h=cut, lty=2, lwd=2)
    if(m[i]>0) identify(x=1:n, y=measu[[i]], n=m[i], cex=1)
  }
}

# local influence
dmax_ulaplm <- function(fit, m=rep(0,2)){
  # cw perturbation
  Delta_cw <- t(fit$N * get_W1(fit$mu, fit$y)) 
  B_cw <- t(Delta_cw) %*% fit$vcov %*% Delta_cw
  eig_cw <- eigen(B_cw, symmetric=T)
  dmax_cw <- abs(eig_cw$vectors[1,])
  
  # rp perturbation
  Delta_rp <- t(fit$N * get_W3(fit$mu, fit$y)) 
  B_rp <- t(Delta_rp) %*% fit$vcov %*% Delta_rp
  eig_rp <- eigen(B_rp, symmetric=T)
  dmax_rp <- abs(eig_rp$vectors[1,])
  measu <- list(dmax_cw=dmax_cw, dmax_rp=dmax_rp)
  
  # prep plot
  labs <- c(expression("dmax"["i"] ~ ": case-weight perturbation"),
            expression("dmax"["i"] ~ ": response perturbation"))
  par(mar=c(4.5,5,1,1), mfrow=c(1,2), pch=19, cex.lab=1.3, cex.axis=1)
  
  # plot
  n <- nrow(fit$N)
  for(i in 1:2){
    cut <- mean(measu[[i]]) + 2*sd(measu[[i]])
    plot(measu[[i]], x=1:n, ylab=labs[i], xlab="index")
    abline(h=cut, lty=2, lwd=2)
    if(m[i]>0) identify(x=1:n, y=measu[[i]], n=m[i], cex=1)
  }
}

# # simu data
# dat <- gen_data(n=200, R=1)
# X <- dat$X
# B_list <- list(dat$B1, dat$B2)
# y <- dat$y1
# M_list <- list(dat$M1, dat$M2)
# 
# # model
# fit <- fit_ulaplm(X, B_list, y, M_list)
# 
# # summary
# fit$beta
# sqrt(diag(fit$vcov)[1:3])
# fit$alpha
# fit$edf #gam(y~X-1+s(dat$t1)+s(dat$t2))$edf
# 
# # residual
# res_ulaplm(fit)
# 
# # local influ
# Bi_ulaplm(fit)
# dmax_ulaplm(fit)
# 
# # plot prep
# palet <- viridis(3, direction=-1)[-1]
# par(mar=c(4.5,5,1,1), mfrow=c(1,2), cex.lab=1.3, cex.axis=1)
# 
# # estimated vs true: f1
# ids1 <- order(dat$t1)
# plot(dat$f1[ids1]~dat$t1[ids1], ylab="f1", xlab="t1", ylim=c(-1.2,1.4),
#      lwd=2, type="l", col=palet[1])
# lines(fit$f1[ids1]~dat$t1[ids1], col=palet[2], lwd=2, lty=2)
# polygon(c(dat$t1[ids1], rev(dat$t1[ids1])),
#         c(fit$f1_upp[ids1], rev(fit$f1_low[ids1])),
#         col=adjustcolor(palet[2], alpha=0.3), border=NA)
# legend("top", c("f1 true", "f1 fitted"), lty=1:2, lwd=2,
#        col=palet, cex=1, title="", horiz="T", bty="n", y.intersp=0.2)
# 
# # estimated vs true: f2
# ids2 <- order(dat$t2)
# plot(dat$f2[ids2]~dat$t2[ids2], ylab="f2", xlab="t2", ylim=c(-3.5,1.8),
#      cex.lab=1.2, cex.axis=1, lwd=2, type="l", col=palet[1])
# lines(fit$f2[ids2]~dat$t2[ids2], col=palet[2], lwd=2, lty=2)
# polygon(c(dat$t2[ids2], rev(dat$t2[ids2])),
#         c(fit$f2_upp[ids2], rev(fit$f2_low[ids2])),
#         col=adjustcolor(palet[2], alpha=0.3), border=NA)
# legend("top", c("f2 true", "f2 fitted"), lty=1:2, lwd=2,
#        col=palet, cex=1, title="", horiz="T", bty="n", y.intersp=0.2)
