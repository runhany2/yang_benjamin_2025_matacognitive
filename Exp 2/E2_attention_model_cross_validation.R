# setup ----
library(tidyverse)

all_data <- read.csv("E2_data.csv")
all_data$cond = factor(all_data$cond, levels=c('SP','ctrl'))
all_data$setSize = factor(all_data$setSize, levels=c(2,4,8))

mu_n = 0
sigma_n = 1
sdt_func <- function(x,mu_s,sigma_s) {
  integrate(function (y) {
    (1/(sigma_s*sqrt(2*pi)))*exp(1)^((-1/2)*((y-mu_s)/sigma_s)^2) * 
      pnorm(y,mu_n,sigma_n)^(x-1)}, lower=-Inf, upper=Inf)$value + 
    0.5*integrate(function (y) {
      (x-1)*
        ((1/(sigma_n*sqrt(2*pi)))*exp(1)^((-1/2)*(((y-mu_n)/sigma_n)^2)))*
        pnorm(y,mu_n,sigma_n)^(x-2)*
        pnorm(y,mu_s,sigma_s)}, lower=-Inf, upper=Inf)$value}

# cross validation of the whole data set ----
n_subset <- 5
iter <- 200
d_range <- seq(0.3, 0.9, 0.01)
sd_range <- seq(1.2, 2.5, 0.01) 
d_sd <- length(d_range) * length(sd_range)

output <- data.frame(matrix(NA,nrow=iter*n_subset,ncol=18))
colnames(output) <- c('iter','nsubset',
                      'm1mu1','m1sigma1','m1mu2','m1sigma2','m1rss',
                      'm2mu1','m2sigma1','m2mu2','m2rss',
                      'm3mu1','m3sigma1','m3sigma2','m3rss',
                      'm4mu1','m4sigma1','m4rss')

m = 1
for (n in 1:iter) {
  shuffle_index <- sample(rep(1:n_subset, each = 50400/n_subset))
  shuffle_data <- cbind(all_data, shuffle_index = rep(shuffle_index,2))
  for (i in 1:n_subset) {
    train_data <- shuffle_data[which(shuffle_data$shuffle_index!=i),]
    test_data <- shuffle_data[which(shuffle_data$shuffle_index==i),]
    
    agg_train = aggregate(accuracy ~ setSize + cond, data = train_data, FUN = mean)
    y_sp_train = agg_train[which(agg_train$cond == "SP"),]$accuracy
    y_ctrl_train = agg_train[which(agg_train$cond == "ctrl"),]$accuracy
    
    agg_test = aggregate(accuracy ~ setSize + cond, data = test_data, FUN = mean)
    y_sp_test = agg_test[which(agg_test$cond == "SP"),]$accuracy
    y_ctrl_test = agg_test[which(agg_test$cond == "ctrl"),]$accuracy
    
    # models 
    all_tb <- tibble(mu=rep(d_range,each=length(sd_range)),
                     sigma=rep(sd_range,length(d_range)),
                     RSS_sp=NA,
                     RSS_ctrl=NA,
                     RSS_total=NA,
                     mu2=NA,
                     sigma2=NA,
                     RSS_mu2=NA,
                     RSS_sigma2=NA)
    
    all_tb$mu2[1:d_sd] = list(d_range)
    all_tb$sigma2[1:d_sd] = list(sd_range)
    all_tb$RSS_mu2[1:d_sd] = list(rep(NA,length(d_range)))
    all_tb$RSS_sigma2[1:d_sd] = list(rep(NA,length(sd_range)))
    
    for (j in 1:nrow(all_tb)) {
      y_predicted <- c(sdt_func(2,all_tb$mu[j],all_tb$sigma[j]),
                       sdt_func(4,all_tb$mu[j],all_tb$sigma[j]),
                       sdt_func(8,all_tb$mu[j],all_tb$sigma[j]))
      
      all_tb$RSS_sp[j] <- sum((y_predicted-y_sp_train)^2)
      all_tb$RSS_ctrl[j] <- sum((y_predicted-y_ctrl_train)^2)
      all_tb$RSS_total[j] <- all_tb$RSS_sp[j] + all_tb$RSS_ctrl[j]
      
      for (k in 1:length(d_range)){
        y_predicted_sp <- c(sdt_func(2,all_tb$mu[j],all_tb$sigma[j]),
                            sdt_func(4,all_tb$mu[j],all_tb$sigma[j]),
                            sdt_func(8,all_tb$mu[j],all_tb$sigma[j]))
        
        y_predicted_ctrl <- c(sdt_func(2,all_tb$mu2[[j]][k],all_tb$sigma[j]),
                              sdt_func(4,all_tb$mu2[[j]][k],all_tb$sigma[j]),
                              sdt_func(8,all_tb$mu2[[j]][k],all_tb$sigma[j]))
        
        temp_RSS_SP <- sum((y_predicted_sp-y_sp_train)^2)
        temp_RSS_ctrl <- sum((y_predicted_ctrl-y_ctrl_train)^2)
        
        all_tb$RSS_mu2[[j]][k] <- temp_RSS_SP + temp_RSS_ctrl
      }
      
      for (k in 1:length(sd_range)){
        y_predicted_sp <- c(sdt_func(2,all_tb$mu[j],all_tb$sigma[j]),
                            sdt_func(4,all_tb$mu[j],all_tb$sigma[j]),
                            sdt_func(8,all_tb$mu[j],all_tb$sigma[j]))
        
        y_predicted_ctrl <- c(sdt_func(2,all_tb$mu[j],all_tb$sigma2[[j]][k]),
                              sdt_func(4,all_tb$mu[j],all_tb$sigma2[[j]][k]),
                              sdt_func(8,all_tb$mu[j],all_tb$sigma2[[j]][k]))
        
        temp_RSS_SP <- sum((y_predicted_sp-y_sp_train)^2)
        temp_RSS_ctrl <- sum((y_predicted_ctrl-y_ctrl_train)^2)
        
        all_tb$RSS_sigma2[[j]][k] <- temp_RSS_SP + temp_RSS_ctrl
      }
      
    }
    
    output[m,1] <- n
    output[m,2] <- i
    #model1 2mu-2sigma params
    model1_mu_sp <- all_tb[which.min(all_tb$RSS_sp),]$mu
    model1_sigma_sp <- all_tb[which.min(all_tb$RSS_sp),]$sigma
    model1_mu_ctrl <- all_tb[which.min(all_tb$RSS_ctrl),]$mu
    model1_sigma_ctrl <- all_tb[which.min(all_tb$RSS_ctrl),]$sigma
    
    y_predicted_sp <- c(sdt_func(2,model1_mu_sp,model1_sigma_sp),
                        sdt_func(4,model1_mu_sp,model1_sigma_sp),
                        sdt_func(8,model1_mu_sp,model1_sigma_sp))
    
    y_predicted_ctrl <- c(sdt_func(2,model1_mu_ctrl,model1_sigma_ctrl),
                          sdt_func(4,model1_mu_ctrl,model1_sigma_ctrl),
                          sdt_func(8,model1_mu_ctrl,model1_sigma_ctrl))
    
    output[m,3] <- model1_mu_sp
    output[m,4] <- model1_sigma_sp
    output[m,5] <- model1_mu_ctrl 
    output[m,6] <- model1_sigma_ctrl
    output[m,7] <- sum((y_predicted_sp-y_sp_test)^2) + sum((y_predicted_ctrl-y_ctrl_test)^2)
    
    #model2 2mu-1sigma params    
    all_tb <- all_tb %>%
      mutate(min_RSS_mu2 = map_dbl(RSS_mu2, ~ min(.x)),
             min_RSS_mu2_index = map_int(RSS_mu2, ~ which.min(.x)), 
             min_RSS_sigma2 = map_dbl(RSS_sigma2, ~ min(.x)),
             min_RSS_sigma2_index = map_int(RSS_sigma2, ~ which.min(.x)))
    
    model2_mu_sp <- all_tb[which.min(all_tb$min_RSS_mu2),]$mu
    model2_sigma_sp <- all_tb[which.min(all_tb$min_RSS_mu2),]$sigma
    model2_mu_ctrl <- all_tb[which.min(all_tb$min_RSS_mu2),]$mu2[[1]][all_tb[which.min(all_tb$min_RSS_mu2),]$min_RSS_mu2_index]
    model2_sigma_ctrl <- all_tb[which.min(all_tb$min_RSS_mu2),]$sigma
    
    
    y_predicted_sp <- c(sdt_func(2,model2_mu_sp,model2_sigma_sp),
                        sdt_func(4,model2_mu_sp,model2_sigma_sp),
                        sdt_func(8,model2_mu_sp,model2_sigma_sp))
    
    y_predicted_ctrl <- c(sdt_func(2,model2_mu_ctrl,model2_sigma_ctrl),
                          sdt_func(4,model2_mu_ctrl,model2_sigma_ctrl),
                          sdt_func(8,model2_mu_ctrl,model2_sigma_ctrl))
    
    output[m,8] <- model2_mu_sp
    output[m,9] <- model2_sigma_sp
    output[m,10] <- model2_mu_ctrl
    output[m,11] <- sum((y_predicted_sp-y_sp_test)^2) + sum((y_predicted_ctrl-y_ctrl_test)^2)
    
    #model3 1mu-2sigma params    
    model3_mu_sp <- all_tb[which.min(all_tb$min_RSS_sigma2),]$mu
    model3_sigma_sp <- all_tb[which.min(all_tb$min_RSS_sigma2),]$sigma
    model3_mu_ctrl <- all_tb[which.min(all_tb$min_RSS_sigma2),]$mu
    model3_sigma_ctrl <- all_tb[which.min(all_tb$min_RSS_sigma2),]$sigma2[[1]][all_tb[which.min(all_tb$min_RSS_sigma2),]$min_RSS_sigma2_index]
    
    
    y_predicted_sp <- c(sdt_func(2,model3_mu_sp,model3_sigma_sp),
                        sdt_func(4,model3_mu_sp,model3_sigma_sp),
                        sdt_func(8,model3_mu_sp,model3_sigma_sp))
    
    y_predicted_ctrl <- c(sdt_func(2,model3_mu_ctrl,model3_sigma_ctrl),
                          sdt_func(4,model3_mu_ctrl,model3_sigma_ctrl),
                          sdt_func(8,model3_mu_ctrl,model3_sigma_ctrl))
    
    output[m,12] <- model3_mu_sp 
    output[m,13] <- model3_sigma_sp
    output[m,14] <- model3_sigma_ctrl
    output[m,15] <- sum((y_predicted_sp-y_sp_test)^2) + sum((y_predicted_ctrl-y_ctrl_test)^2)
    
    
    #model4 1mu-1sigma params
    model4_mu_sp <- all_tb[which.min(all_tb$RSS_total),]$mu
    model4_sigma_sp <- all_tb[which.min(all_tb$RSS_total),]$sigma
    model4_mu_ctrl <- all_tb[which.min(all_tb$RSS_total),]$mu
    model4_sigma_ctrl <- all_tb[which.min(all_tb$RSS_total),]$sigma
    
    y_predicted_sp <- c(sdt_func(2,model4_mu_sp,model4_sigma_sp),
                        sdt_func(4,model4_mu_sp,model4_sigma_sp),
                        sdt_func(8,model4_mu_sp,model4_sigma_sp))
    
    y_predicted_ctrl <- c(sdt_func(2,model4_mu_ctrl,model4_sigma_ctrl),
                          sdt_func(4,model4_mu_ctrl,model4_sigma_ctrl),
                          sdt_func(8,model4_mu_ctrl,model4_sigma_ctrl))
    
    output[m,16] <- model4_mu_sp
    output[m,17] <- model4_sigma_sp
    output[m,18] <- sum((y_predicted_sp-y_sp_test)^2) + sum((y_predicted_ctrl-y_ctrl_test)^2)
    print(m)
    m = m + 1
    
  }
}

# write.csv(output,"newoutput.csv")

