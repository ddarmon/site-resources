X = read.csv('lorenz.dat', sep = ' ', header = FALSE)

X = X[5000:dim(X)[1], ]

X = X[ seq(1, dim(X)[1], 40), ]

x = X[, 1]

N.data = length(x)

ntrain = 300

xtrain = x[1:ntrain]

aar = function(ts, order, tau) {
  stopifnot(require(mgcv))
  
  fit = gam(as.formula(auto.formula(order)), data = design.matrix.from.ts(ts, order, tau))
  
  return(fit)
}

auto.formula = function(order){
  inputs = paste0("s(lag", 1:order,")", collapse = "+")
  form = paste("lag0 ~ ", inputs)
  return(form)
}

design.matrix.from.ts = function(ts, order, tau) {
  n = length(ts)
  
  x = ts[(order*tau + 1):n]
  
  for (lag in 1:order) {
    x = cbind(x, ts[(order*tau + 1 - tau*lag):(n - lag*tau)])
  }
  
  colnames(x) = c("lag0", paste0("lag", 1:order))
  
  return(as.data.frame(x))
}

tau = 1
order = 5

# design.matrix.from.ts(x, order = order, tau = tau)[1:10, ]
# x[1:10]

inds = 1:length(xtrain)

# x = sin(inds)

xaar = aar(xtrain, order = order, tau = tau)

fit.xaar = fitted(xaar)

pdf('phase-plot.pdf')
plot(x[1:(length(xtrain) - tau)], xtrain[(tau+1):length(xtrain)], pch = 1, cex = 1, xlab = 'x(t)', ylab = 'x(t + tau)', col = 'blue')
points(xtrain[((order-1)*tau+1):(length(xtrain) - tau)], fit.xaar, pch = 16, cex = 0.5, col = 'red')
dev.off()

pdf('aar-train-set.pdf')
plot(inds, xtrain, type = 'l', col = 'blue', xlab = 't', ylab = 'x(t)')
lines(inds[(tau*order+1):length(inds)], fitted(xaar), type = 'l', col = 'red')
dev.off()

cat(paste0('The MSE on the training set using a additive AR(', order, ') is: ', mean((fit.xaar - xtrain[(order*tau+1):length(xtrain)])^2)), '\n')

xtest = x[(ntrain+1):length(x)]

inds = 1:length(xtest)

out.of.sample = design.matrix.from.ts(xtest, order = order, tau = tau)

preds = predict(xaar, newdata = out.of.sample)

pdf('aar-test-set.pdf')
plot(inds, xtest, type = 'l', col = 'blue', xlab = 't', ylab = 'x(t)')
lines(inds[(tau*order+1):length(inds)], preds, col = 'red')
dev.off()

cat(paste0('The MSE on the test set using a additive AR(', order, ') is: ', mean((preds - xtest[(order*tau+1):length(xtest)])^2)), '\n')

pdf('partial-response-function.pdf')
plot(xaar, pages = 1)
dev.off()

# Use linear autoregression.

library(tseries)

inds = 1:length(xtrain)

p = order

xlar = arma(xtrain, order = c(p,0))

fit.xlar = fitted(xlar)

pdf('lar-train-set.pdf')
plot(inds, xtrain, type = 'l', col = 'blue', xlab = 't', ylab = 'x(t)')
lines(fit.xlar, col = 'red')
dev.off()

cat(paste0('The MSE on the training set using a linear AR(', p, ') is: ', mean((fit.xlar[(p+1):length(xtrain)] - xtrain[(p+1):length(xtrain)])^2)), '\n')

lar.coeff = xlar$coef

test.xlar = rep(0, length(xtest))

test.xlar[1:p] = NA

for (ind in 1:(length(xtest) - p)){
  test.xlar[p+ind] = sum(lar.coeff*c(xtest[ind:(p+ind - 1)], 1))
}

pdf('lar-test-set.pdf')
plot(xtest, col = 'blue', type = 'l', xlab = 't', ylab = 'x(t)')
lines(test.xlar, col = 'red')
dev.off()

cat(paste0('The MSE on the test set using a linear AR(', p, ') is: ', mean((test.xlar[(p+1):length(xtest)] - xtest[(p+1):length(xtest)])^2)), '\n')

# Predict several steps ahead.

# predictions = rep(0, length(xtest))
# 
# predictions[1:(order+1)] = xtest[1:(order+1)]
# 
# for (ind in 1:length(xtest)){
#   input = rbind(rev(predictions[ind:(order+ind)]))
#   colnames(input) = c("lag0", paste0("lag", 1:order))
#   input = as.data.frame(input)
#   
#   predictions[order+1+ind] = predict(xaar, newdata = input)
# }
# 
# plot(predictions[1:10], type = 'l')