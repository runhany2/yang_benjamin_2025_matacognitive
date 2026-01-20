# setup ----
library(tidyverse)

all_data <- read.csv("E2_data.csv")
all_data$cond = factor(all_data$cond, levels=c('SP','ctrl'))
all_data$setSize = factor(all_data$setSize, levels=c(2,4,8))

all_data <- all_data[which(all_data$iti<2 & all_data$iti>0.2 & all_data$cond=='SP'),]

sw_func <- function(x, gamma, alpha, theta) {
  ifelse(x > theta ,alpha/(sqrt(2*pi*abs(x-theta)^3)) * exp(-(alpha-gamma*(x-theta))^2/(2*(x-theta))), 0)
}

density_0 <- density(all_data$iti)
y = density_0$y
x = density_0$x
swfit_0 <- nls(y ~ sw_func(x, gamma, alpha, theta), 
               start=list(gamma=2, alpha=1, theta=0.2))

theta0 <- coef(swfit_0)[3]

sw_func <- function(x, gamma, alpha) {
  ifelse(x > theta0 ,alpha/(sqrt(2*pi*abs(x-theta0)^3)) * exp(-(alpha-gamma*(x-theta0))^2/(2*(x-theta0))), 0)
}

all_data_8 <- all_data[which(all_data$setSize==8),]
density_8 <- density(all_data_8$iti)
all_data_4 <- all_data[which(all_data$setSize==4),]
density_4 <- density(all_data_4$iti)
all_data_2 <- all_data[which(all_data$setSize==2),]
density_2 <- density(all_data_2$iti)

# cross-validation
n_subset <- 4
iter <- 50
g_range <- seq(2, 2.5, 0.01)
a_range <- seq(0.55, 0.75, 0.01) 
g_a <- length(g_range) * length(a_range)
temp_g <- rep(NA,length(g_range))
temp_a <- rep(NA,length(a_range))

# model 1 3gamma 3alpha 
# model 2 3gamma 1alpha
# model 3 1gamma 3alpha 
# model 4 1gamma 1alpha 

output <- data.frame(matrix(NA,nrow=iter*n_subset,ncol=22))
colnames(output) <- c('iter','nsubset',
                      'm1gamma1','m1alpha1','m1gamma2','m1alpha2','m1gamma3','m1alpha3','m1rss',
                      'm2gamma1','m2alpha1','m2gamma2','m2gamma3','m2rss',
                      'm3gamma1','m3alpha1','m3alpha2','m3alpha3','m3rss',
                      'm4gamma1','m4alpha1','m4rss')
m = 1

for (n in 1:iter) {
  shuffle_index <- sample(rep(1:n_subset, each=512/n_subset))
  for (i in 1:n_subset) {
    train_y_8 <- density_8$y[shuffle_index!=i]
    train_x_8 <- density_8$x[shuffle_index!=i]
    train_y_4 <- density_4$y[shuffle_index!=i]
    train_x_4 <- density_4$x[shuffle_index!=i]
    train_y_2 <- density_2$y[shuffle_index!=i]
    train_x_2 <- density_2$x[shuffle_index!=i]
    
    test_y_8 <- density_8$y[shuffle_index==i]
    test_x_8 <- density_8$x[shuffle_index==i]
    test_y_4 <- density_4$y[shuffle_index==i]
    test_x_4 <- density_4$x[shuffle_index==i]
    test_y_2 <- density_2$y[shuffle_index==i]
    test_x_2 <- density_2$x[shuffle_index==i]
    
    all_tb <- tibble(gamma1=rep(g_range,each=length(a_range)),
                     alpha1=rep(a_range,length(g_range)),
                     RSS_8=NA, 
                     RSS_4=NA, 
                     RSS_2=NA, 
                     RSS_all=NA, 
                     gamma2=NA, 
                     gamma3=NA,
                     alpha2=NA,
                     alpha3=NA, 
                     RSS_3gamma=NA,
                     RSS_3alpha=NA)
    all_tb$gamma2[1:g_a] = list(g_range)
    all_tb$gamma3[1:g_a] = list(g_range)
    all_tb$alpha2[1:g_a] = list(a_range)
    all_tb$alpha3[1:g_a] = list(a_range)
    all_tb$RSS_3gamma[1:g_a] = list(rep(NA,length(g_range)))
    all_tb$RSS_3alpha[1:g_a] = list(rep(NA,length(a_range)))
    
    for (j in 1:nrow(all_tb)) { 
      y_predicted_8 <- sw_func(train_x_8,all_tb$gamma1[j],all_tb$alpha1[j])
      y_predicted_4 <- sw_func(train_x_4,all_tb$gamma1[j],all_tb$alpha1[j])
      y_predicted_2 <- sw_func(train_x_2,all_tb$gamma1[j],all_tb$alpha1[j])
      
      all_tb$RSS_8[j] <- sum((y_predicted_8-train_y_8)^2)
      all_tb$RSS_4[j] <- sum((y_predicted_4-train_y_4)^2)
      all_tb$RSS_2[j] <- sum((y_predicted_2-train_y_2)^2)
      all_tb$RSS_all[j] <- all_tb$RSS_8[j] + all_tb$RSS_4[j] + all_tb$RSS_2[j]
      
      for (k in 1:length(g_range)){
        for (g in 1:length(g_range)) {
          y_predicted_8 <- sw_func(train_x_8,all_tb$gamma1[j],all_tb$alpha1[j])
          y_predicted_4 <- sw_func(train_x_4,all_tb$gamma2[[j]][k],all_tb$alpha1[j])
          y_predicted_2 <- sw_func(train_x_2,g_range[g],all_tb$alpha1[j])
          
          temp_g[g] <- sum((y_predicted_8-train_y_8)^2) + 
            sum((y_predicted_4-train_y_4)^2) + 
            sum((y_predicted_2-train_y_2)^2)
          
        }
        all_tb$gamma3[[j]][k] <- g_range[which.min(temp_g)]
        all_tb$RSS_3gamma[[j]][k] <- min(temp_g)
      }
      
      for (k in 1:length(a_range)){
        for (a in 1:length(a_range)) {
          y_predicted_8 <- sw_func(train_x_8,all_tb$gamma1[j],all_tb$alpha1[j])
          y_predicted_4 <- sw_func(train_x_4,all_tb$gamma1[j],all_tb$alpha2[[j]][k])
          y_predicted_2 <- sw_func(train_x_2,all_tb$gamma1[j],a_range[a])
          
          temp_a[a] <- sum((y_predicted_8-train_y_8)^2) + 
            sum((y_predicted_4-train_y_4)^2) + 
            sum((y_predicted_2-train_y_2)^2)
        }
        all_tb$alpha3[[j]][k] <- a_range[which.min(temp_a)]
        all_tb$RSS_3alpha[[j]][k] <- min(temp_a)
      }
      
    }
  output[m,1] <- n 
  output[m,2] <- i 
  
  # model 1 3gamma 3alpha 
  model1_gamma_8 <- all_tb[which.min(all_tb$RSS_8),]$gamma1
  model1_alpha_8 <- all_tb[which.min(all_tb$RSS_8),]$alpha1
  model1_gamma_4 <- all_tb[which.min(all_tb$RSS_4),]$gamma1
  model1_alpha_4 <- all_tb[which.min(all_tb$RSS_4),]$alpha1
  model1_gamma_2 <- all_tb[which.min(all_tb$RSS_2),]$gamma1
  model1_alpha_2 <- all_tb[which.min(all_tb$RSS_2),]$alpha1
  
  y_predicted_8 <- sw_func(test_x_8,model1_gamma_8,model1_alpha_8)
  y_predicted_4 <- sw_func(test_x_4,model1_gamma_4,model1_alpha_4)
  y_predicted_2 <- sw_func(test_x_2,model1_gamma_2,model1_alpha_2) 
  
  output[m,3] <- model1_gamma_8 
  output[m,4] <- model1_alpha_8
  output[m,5] <- model1_gamma_4 
  output[m,6] <- model1_alpha_4
  output[m,7] <- model1_gamma_2
  output[m,8] <- model1_alpha_2
  output[m,9] <- sum((y_predicted_8-test_y_8)^2) + 
    sum((y_predicted_4-test_y_4)^2) +
    sum((y_predicted_2-test_y_2)^2) 
  
  # model 2 3gamma 1alpha
  all_tb <- all_tb %>%
    mutate(min_RSS_3gamma = map_dbl(RSS_3gamma, ~ min(.x)),
           min_RSS_3gamma_index = map_int(RSS_3gamma, ~ which.min(.x)), 
           min_RSS_3alpha = map_dbl(RSS_3alpha, ~ min(.x)),
           min_RSS_3alpha_index = map_int(RSS_3alpha, ~ which.min(.x)))
  
  model2_gamma_8 <- all_tb[which.min(all_tb$min_RSS_3gamma),]$gamma1
  model2_alpha_8 <- all_tb[which.min(all_tb$min_RSS_3gamma),]$alpha1
  model2_gamma_4 <- all_tb[which.min(all_tb$min_RSS_3gamma),]$gamma2[[1]][all_tb[which.min(all_tb$min_RSS_3gamma),]$min_RSS_3gamma_index]
  model2_alpha_4 <- all_tb[which.min(all_tb$min_RSS_3gamma),]$alpha1
  model2_gamma_2 <- all_tb[which.min(all_tb$min_RSS_3gamma),]$gamma3[[1]][all_tb[which.min(all_tb$min_RSS_3gamma),]$min_RSS_3gamma_index]
  model2_alpha_2 <- all_tb[which.min(all_tb$min_RSS_3gamma),]$alpha1
  
  y_predicted_8 <- sw_func(test_x_8,model2_gamma_8,model2_alpha_8)
  y_predicted_4 <- sw_func(test_x_4,model2_gamma_4,model2_alpha_4)
  y_predicted_2 <- sw_func(test_x_2,model2_gamma_2,model2_alpha_2) 
  
  output[m,10] <- model2_gamma_8 
  output[m,11] <- model2_alpha_8
  output[m,12] <- model2_gamma_4 
  output[m,13] <- model2_gamma_2
  output[m,14] <- sum((y_predicted_8-test_y_8)^2) + 
    sum((y_predicted_4-test_y_4)^2) +
    sum((y_predicted_2-test_y_2)^2) 
  
  # model 3 1gamma 3alpha 
  model3_gamma_8 <- all_tb[which.min(all_tb$min_RSS_3alpha),]$gamma1
  model3_alpha_8 <- all_tb[which.min(all_tb$min_RSS_3alpha),]$alpha1
  model3_gamma_4 <- all_tb[which.min(all_tb$min_RSS_3alpha),]$gamma1
  model3_alpha_4 <- all_tb[which.min(all_tb$min_RSS_3alpha),]$alpha2[[1]][all_tb[which.min(all_tb$min_RSS_3alpha),]$min_RSS_3alpha_index]
  model3_gamma_2 <- all_tb[which.min(all_tb$min_RSS_3alpha),]$gamma1
  model3_alpha_2 <- all_tb[which.min(all_tb$min_RSS_3alpha),]$alpha3[[1]][all_tb[which.min(all_tb$min_RSS_3alpha),]$min_RSS_3alpha_index]
  
  y_predicted_8 <- sw_func(test_x_8,model3_gamma_8,model3_alpha_8)
  y_predicted_4 <- sw_func(test_x_4,model3_gamma_4,model3_alpha_4)
  y_predicted_2 <- sw_func(test_x_2,model3_gamma_2,model3_alpha_2) 
  
  output[m,15] <- model3_gamma_8 
  output[m,16] <- model3_alpha_8
  output[m,17] <- model3_alpha_4
  output[m,18] <- model3_alpha_2
  output[m,19] <- sum((y_predicted_8-test_y_8)^2) + 
    sum((y_predicted_4-test_y_4)^2) +
    sum((y_predicted_2-test_y_2)^2) 
  
  # model 4 1gamma 1alpha 
  model4_gamma_8 <- all_tb[which.min(all_tb$RSS_all),]$gamma1
  model4_alpha_8 <- all_tb[which.min(all_tb$RSS_all),]$alpha1
  model4_gamma_4 <- all_tb[which.min(all_tb$RSS_all),]$gamma1
  model4_alpha_4 <- all_tb[which.min(all_tb$RSS_all),]$alpha1
  model4_gamma_2 <- all_tb[which.min(all_tb$RSS_all),]$gamma1
  model4_alpha_2 <- all_tb[which.min(all_tb$RSS_all),]$alpha1
  
  y_predicted_8 <- sw_func(test_x_8,model4_gamma_8,model4_alpha_8)
  y_predicted_4 <- sw_func(test_x_4,model4_gamma_4,model4_alpha_4)
  y_predicted_2 <- sw_func(test_x_2,model4_gamma_2,model4_alpha_2) 
  
  output[m,20] <- model4_gamma_8 
  output[m,21] <- model4_alpha_8
  output[m,22] <- sum((y_predicted_8-test_y_8)^2) + 
    sum((y_predicted_4-test_y_4)^2) +
    sum((y_predicted_2-test_y_2)^2) 
  print(m)
  m = m + 1
  }
}


