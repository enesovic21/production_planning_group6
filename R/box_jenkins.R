# Conditional least squares for a user-specified order. Reflection coefficients
# keep the AR stationary and the MA invertible during minimization.
pp_cls <- function(x, p, d, q, constant) {
  y <- as.numeric(x)
  z <- if (d) diff(y, differences = d) else y
  offset <- isTRUE(constant) && d < 2L
  scale <- max(1, stats::sd(z))
  reflection <- function(v) {
    a <- numeric()
    for (k in 0.9999 * tanh(v)) a <- c(a - k * rev(a), k)
    a
  }
  decode <- function(v) c(reflection(v[seq_len(p)]),
                           -reflection(v[p + seq_len(q)]),
                           if (offset) mean(z) + scale * v[p + q + 1L])
  # First p values condition the fit. Earlier shocks are zero.
  errors <- function(b) {
    u <- if (offset) z - b[p+q+1L] else z
    e <- if (p) as.numeric(stats::filter(u, c(1, -b[seq_len(p)]), sides = 1)) else u
    e <- e[seq.int(p+1L,length(u))]
    if (q) e <- as.numeric(stats::filter(e,-b[p+seq_len(q)],method="recursive"))
    e
  }
  loss <- function(v) mean((errors(decode(v))/scale)^2)
  npar <- p + q + as.integer(offset)
  v <- numeric(npar)
  if (npar) {
    if (p == 1L && !offset && q == 0L && sum(head(z,-1)^2)>0) {
      slope <- sum(head(z,-1)*tail(z,-1))/sum(head(z,-1)^2)
      v[1] <- atanh(max(-.999999,min(.999999,slope/.9999)))
    }
    fit <- stats::optim(v, loss, method="L-BFGS-B",
      lower=c(rep(-8,p+q), if(offset) -Inf), upper=c(rep(8,p+q), if(offset) Inf),
      control=list(maxit=1000, factr=1e5, ndeps=rep(1e-5,npar)))
    if (fit$convergence != 0L) fit <- stats::optim(fit$par,loss,method="BFGS",
      control=list(maxit=1000,reltol=1e-10,ndeps=rep(1e-5,npar)))
    if (fit$convergence != 0L) pp_stop("Least squares did not converge. Try smaller orders.")
    v <- fit$par
  }
  b <- decode(v)
  e <- errors(b)
  if (length(e) <= npar) pp_stop("Provide more data or reduce the model orders.")
  model <- forecast::Arima(x, order=c(p,d,q), include.mean=offset && d==0L,
    include.drift=offset && d==1L, method="CSS", fixed=if(npar) b else NULL)
  model$sigma2 <- sum(e^2)/(length(e)-npar)
  # Use the same conditional shocks for fitting and the one-step forecast.
  center <- if (offset) b[npar] else 0
  next_z <- center
  if (p) next_z <- next_z + sum(b[seq_len(p)] * rev(tail(z-center,p)))
  if (q) next_z <- next_z + sum(b[p+seq_len(q)] * rev(tail(e,q)))
  if (d) for (j in rev(seq_len(d))) {
    next_z <- next_z + if (j==1L) tail(y,1L) else tail(diff(y,differences=j-1L),1L)
  }
  model$cls_next <- next_z
  model$residuals[] <- c(rep(NA_real_,p+d),e)
  if (npar) {
    jac <- vapply(seq_len(npar), function(i) {
      step <- numeric(npar)
      step[i] <- 1e-5 * max(1,abs(b[i]))
      (errors(b+step)-errors(b-step))/(2*step[i])
    }, numeric(length(e)))
    model$var.coef <- tryCatch(model$sigma2 * solve(crossprod(jac)),
      error=function(err) matrix(NA_real_,npar,npar))
  }
  model
}

