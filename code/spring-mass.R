# mass = c(0.13, 0.135, 0.144, 0.155, 0.19, 0.21, 0.225)

mass = seq(0.1, 0.3, by = .01)

k.true = 13.5

a = 1/20

n.trials = 10000

fit.mines   = rep(0, n.trials)

fit.allains.intercept = rep(0, n.trials)

fit.allains.no.intercept = rep(0, n.trials)

fit.students = rep(0, n.trials)

period.true = 2*pi*sqrt(mass/k.true)

# He uses 0.03, I think

gaussian.noise.level = 0.5

for (ind in 1:n.trials){
#   noise = runif(n = length(mass), min = -a, max = a)  
    noise = gaussian.noise.level*rnorm(n = length(mass))
    period =  period.true + noise
  
#   plot(mass, period)
  
  # Do the fit my (i.e. the *right*) way.
  
  model = lm(period ~ sqrt(mass) + 0)
  
  C = model$coefficients[length(model$coefficients)]
  
  k.fit.mine = (2*pi/C)^2
  
  fit.mines[ind] = k.fit.mine
  
  # Do the fit Allain's way.
  
  # NOTE: By toggling the '+ 0' on and off, we can see that
  # we either make the estimator unbiased (when we don't have
  # '+ 0') but higher variance, or biased but lower variance.
  # The bias/variance tradeoff strikes again!
  
  # This occurs because after we've squared, our
  # mean regression function becomes biased by the
  # variance of the noise!
    
  # Without the intercept
    
  model.allain.no.intercept = lm(period^2 ~ mass + 0)
  
  k.fit.allain.no.intercept = (2*pi)^2/model.allain.no.intercept$coefficients[length(model.allain.no.intercept$coefficients)]
  
  fit.allains.no.intercept[ind] = k.fit.allain.no.intercept
    
  # With the intercept
    
    model.allain.intercept = lm(period^2 ~ mass)
    
    k.fit.allain.intercept = (2*pi)^2/model.allain.intercept$coefficients[length(model.allain.intercept$coefficients)]
    
    fit.allains.intercept[ind] = k.fit.allain.intercept
    
  # Do the fit the students' way.
  
  k.fit.students = mean((2*pi)^2*mass/period^2)
  
  fit.students[ind] = k.fit.students
}


png('mass-vs-period.png')
plot(mass, period, ylim = c(0.3, 1))
lines(mass, period.true, col = 'red')
dev.off()

png('estimator-densities.png')
# c(5, 25)
plot(density(fit.mines), col = 'blue', ylim = c(0, 0.3), xlim = c(-5, 40), xlab = 'Estimated k', ylab = 'Estimated Density', main = '')

lines(density(fit.allains.no.intercept), col = 'red')
lines(density(fit.allains.intercept), col = 454)
lines(density(fit.students), col = 'green')

abline(v = k.true)
legend('topright', c(expression(paste('Using ', sqrt(m))), expression(paste('Using ', m, ' + Intercept')), expression(paste('Using ', m, ' + No Intercept')), 'Using Averaging'), col = c('blue', 454, 'red', 'green'), lty = c(1, 1, 1, 1), cex = 1)
dev.off()

mean(fit.allains.no.intercept)
mean(fit.allains.intercept)
mean(fit.mines)
mean(fit.students)