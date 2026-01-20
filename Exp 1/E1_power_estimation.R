# sp gabor powertesting 
library(ggplot2)

x = seq(1,6)
func <- function(x,a,b){a + b*x} 

# sp performance
sp_y = c() 
sp_intercept = 0.87
sp_slope = -0.012
for (i in x) {
  sp_y[i] = func(x[i],sp_intercept,sp_slope)
}

# ctrl performance
ctrl_y = c() 
ctrl_intercept = 0.85
ctrl_slope = -0.012
for (i in x) {
  ctrl_y[i] = func(x[i],ctrl_intercept,ctrl_slope)
}

plot(sp_y~x, ylim=c(0.75,0.9))
points(ctrl_y~x)

# simulation
sd = 0.06
iterations = 10000
all_pvalues = matrix(NA,60,iterations)
perc_sig = c()
for (n in 10:30){
  for (sim_n in 1:iterations){
    #generate data for sp
    sp_y_raw = matrix(NA,n,length(sp_y)) 
    for (i in 1:length(sp_y)){
      sp_y_raw[,i] = rnorm(n,sp_y[i],sd)
    }
    sp_y_raw[sp_y_raw >= 1] = 1
    sp_y_raw_subject_mean = rowMeans(sp_y_raw)
    #generate data for ctrl
    ctrl_y_raw = matrix(NA,n,length(ctrl_y)) 
    for (i in 1:length(ctrl_y)){
      ctrl_y_raw[,i] = rnorm(n,ctrl_y[i],sd)
    }
    ctrl_y_raw[ctrl_y_raw >= 1] = 1
    ctrl_y_raw_subject_mean = rowMeans(ctrl_y_raw)
    # significance test 
    test = t.test(sp_y_raw_subject_mean, ctrl_y_raw_subject_mean, paired = T)
    all_pvalues[n,sim_n] = test$p.value
  }
  perc_sig[n] = mean(all_pvalues[c(n),]<0.05)
}
perc_sig
powerplot <- as.data.frame(cbind(seq(1,30),perc_sig))

# plotting outcome
ggplot(powerplot,aes(x=V1, y=perc_sig)) +
  geom_point(size=2.5) + 
  geom_vline(xintercept = 25, color="red", linewidth=1.5) + 
  xlim(10,30) + 
  labs(x = "sample size", y = "power") + 
  theme(axis.text = element_text(size=14),
        axis.title = element_text(size=16))


