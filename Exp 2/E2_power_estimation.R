library(ggplot2)
library(dplyr)
library(ggpubr)
library(reshape2)
##### generate and check raw data #####
# SS     hr_sp    far_sp   hr_ctrl  far_ctrl     dp_SP   dp_ctrl effect_size
# 2   0.8533654 0.1514423 0.8360577 0.1865385 2.0812440 1.8691083  0.21213572
# 4   0.7586538 0.2817308 0.7653846 0.2817308 1.2796865 1.3014388 -0.02175229
# 8   0.7168269 0.3509615 0.7216346 0.3721154 0.9561668 0.9139602  0.04220658


## no difference case, effect size = 0 
# set size 8, sp   hr = 0.700 far = 0.300, dp = 1.05
#             ctrl hr = 0.670 far = 0.330, dp = 0.88
# set size 4, sp   hr = 0.750 far = 0.250, dp = 1.35
#             ctrl hr = 0.723 far = 0.277, dp = 1.18
# set size 2, sp   hr = 0.850 far = 0.150, dp = 2.07
#             ctrl hr = 0.829 far = 0.171, dp = 1.90 

sp_8_hr_nef = 0.7
sp_8_far_nef = 1 - sp_8_hr_nef
ctrl_8_hr_nef = 0.67
ctrl_8_far_nef = 1 - ctrl_8_hr_nef

sp_4_hr_nef = 0.75
sp_4_far_nef = 1 - sp_4_hr_nef
ctrl_4_hr_nef = 0.723
ctrl_4_far_nef = 1 - ctrl_4_hr_nef 

sp_2_hr_nef = 0.85
sp_2_far_nef = 1 - sp_2_hr_nef
ctrl_2_hr_nef = 0.829
ctrl_2_far_nef = 1 - ctrl_2_hr_nef

## small effect size, effect size = 0.1 
# set size 8, sp   hr = 0.700 far = 0.300, dp = 1.05
#             ctrl hr = 0.670 far = 0.330, dp = 0.88
# set size 4, sp   hr = 0.765 far = 0.235, dp = 1.44
#             ctrl hr = 0.720 far = 0.280, dp = 1.17
# set size 2, sp   hr = 0.862 far = 0.138, dp = 2.18
#             ctrl hr = 0.818 far = 0.172, dp = 1.81

sp_8_hr_sef = 0.7
sp_8_far_sef = 1 - sp_8_hr_sef
ctrl_8_hr_sef = 0.67
ctrl_8_far_sef = 1 - ctrl_8_hr_sef

sp_4_hr_sef = 0.765
sp_4_far_sef = 1 - sp_4_hr_sef
ctrl_4_hr_sef = 0.72
ctrl_4_far_sef = 1 - ctrl_4_hr_sef 

sp_2_hr_sef = 0.862
sp_2_far_sef = 1 - sp_2_hr_sef
ctrl_2_hr_sef = 0.818
ctrl_2_far_sef = 1 - ctrl_2_hr_sef


## medium effect size, effect size = 0.15 
# set size 8, sp   hr = 0.700 far = 0.300, dp = 1.05
#             ctrl hr = 0.670 far = 0.330, dp = 0.88
# set size 4, sp   hr = 0.770 far = 0.230, dp = 1.48
#             ctrl hr = 0.719 far = 0.281, dp = 1.16
# set size 2, sp   hr = 0.867 far = 0.133, dp = 2.22
#             ctrl hr = 0.809 far = 0.191, dp = 1.75

sp_8_hr_mef = 0.7
sp_8_far_mef = 1 - sp_8_hr_mef
ctrl_8_hr_mef = 0.67
ctrl_8_far_mef = 1 - ctrl_8_hr_mef

sp_4_hr_mef = 0.77
sp_4_far_mef = 1 - sp_4_hr_mef
ctrl_4_hr_mef = 0.719
ctrl_4_far_mef = 1 - ctrl_4_hr_mef 

sp_2_hr_mef = 0.867
sp_2_far_mef = 1 - sp_2_hr_mef
ctrl_2_hr_mef = 0.809
ctrl_2_far_mef = 1 - ctrl_2_hr_mef

## large effect size, effect size = 0.2
# set size 8, sp   hr = 0.700 far = 0.300, dp = 1.05
#             ctrl hr = 0.670 far = 0.330, dp = 0.88
# set size 4, sp   hr = 0.780 far = 0.220, dp = 1.54
#             ctrl hr = 0.720 far = 0.280, dp = 1.17
# set size 2, sp   hr = 0.870 far = 0.130, dp = 2.25
#             ctrl hr = 0.800 far = 0.200, dp = 1.68

sp_8_hr_lef = 0.7
sp_8_far_lef = 1 - sp_8_hr_lef
ctrl_8_hr_lef = 0.67
ctrl_8_far_lef = 1 - ctrl_8_hr_lef

sp_4_hr_lef = 0.78
sp_4_far_lef = 1 - sp_4_hr_lef
ctrl_4_hr_lef = 0.72
ctrl_4_far_lef = 1 - ctrl_4_hr_lef 

sp_2_hr_lef = 0.87
sp_2_far_lef = 1 - sp_2_hr_lef
ctrl_2_hr_lef = 0.80
ctrl_2_far_lef = 1 - ctrl_2_hr_lef


trial_n = 80

## generate raw data 
all_data = data.frame(matrix(nrow=0,ncol=6))
colnames(all_data) <- c('subnum', 'effectsize', 'setsize', 'cond', 'target', 'resp')

for (n in 1:300){ 
  all_data = rbind(all_data, 
                   # sp_8_nef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_hr_nef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_far_nef)),
                   # ctrl_8_nef 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_hr_nef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n),
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_far_nef)), 
                   # sp_4_nef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_hr_nef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_far_nef)),
                   # ctrl_4_nef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_hr_nef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_far_nef)), 
                   # sp_2_nef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_hr_nef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_far_nef)),
                   # ctrl_2_nef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_hr_nef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('nef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_far_nef)), 
                   
                   
                   # sp_8_sef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_hr_sef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_far_sef)),
                   # ctrl_8_sef 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_hr_sef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n),
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_far_sef)), 
                   # sp_4_sef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_hr_sef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_far_sef)),
                   # ctrl_4_sef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_hr_sef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_far_sef)), 
                   # sp_2_sef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_hr_sef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_far_sef)),
                   # ctrl_2_sef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_hr_sef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('sef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_far_sef)), 
                   
                   # sp_8_mef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_hr_mef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_far_mef)),
                   # ctrl_8_mef 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_hr_mef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n),
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_far_mef)), 
                   # sp_4_mef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_hr_mef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_far_mef)),
                   # ctrl_4_mef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_hr_mef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_far_mef)), 
                   # sp_2_mef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_hr_mef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_far_mef)),
                   # ctrl_2_mef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_hr_mef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('mef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_far_mef)), 
                   
                   # sp_8_lef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_hr_lef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_8_far_lef)),
                   # ctrl_8_lef 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_hr_lef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(8,trial_n),
                              cond=rep("ctrl",trial_n),
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_8_far_lef)), 
                   # sp_4_lef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_hr_lef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_4_far_lef)),
                   # ctrl_4_lef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_hr_lef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(4,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_4_far_lef)), 
                   # sp_2_lef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_hr_lef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("SP",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,sp_2_far_lef)),
                   # ctrl_2_lef
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(1,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_hr_lef)), 
                   data.frame(subnum=rep(n,trial_n),
                              effectsize=rep('lef',trial_n),
                              setsize=rep(2,trial_n),
                              cond=rep("ctrl",trial_n), 
                              target=rep(0,trial_n), 
                              resp=rbinom(trial_n,1,ctrl_2_far_lef))
                   )
}

for (ef in c("nef","sef","mef","lef")){
  for (ss in c(2,4,8)){
    for (cd in c("SP","ctrl")){
      for (t in c(0,1))
        print(c(ef,ss,cd,t,round(nrow(all_data[which(all_data$effectsize==ef&
                                                       all_data$setsize==ss&
                                                       all_data$cond==cd&
                                                       all_data$target==t&
                                                       all_data$resp==1),])/24000,2)))
    }
  }
}

# write.csv(all_data,'diffss_raw.csv')

##### calculate p values at different N and effect sizes #####   
# setwd('C:/Users/runha/Box/runhanyang/Independent Studies/8_SPgabor_diffSS')
all_data <- read.csv("diffss_raw.csv")

# check P(C)
all_data$acc = ifelse(all_data$target==all_data$resp,1,0)

agg_checkacc = aggregate(acc ~ setsize + effectsize + cond, data = all_data, FUN = mean)
agg_checkacc$setsize = factor(agg_checkacc$setsize, levels=c(2,4,8))
agg_checkacc$cond = factor(agg_checkacc$cond, levels=c("SP","ctrl"))

plot_nef <- ggplot(agg_checkacc[which(agg_checkacc$effectsize=="nef"),], aes(x = setsize, y = acc, group = cond, color = cond)) + 
  geom_point(size = 4) + 
  scale_color_manual(values = c("coral","darkgrey")) + 
  labs(title = "no interaction", x = "set sizes", y = "P(C)") + 
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14))

plot_sef <- ggplot(agg_checkacc[which(agg_checkacc$effectsize=="sef"),], aes(x = setsize, y = acc, group = cond, color = cond)) + 
  geom_point(size = 4) + 
  scale_color_manual(values = c("coral","darkgrey")) + 
  labs(title = "small interaction", x = "set sizes", y = "P(C)") + 
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14))

plot_mef <- ggplot(agg_checkacc[which(agg_checkacc$effectsize=="mef"),], aes(x = setsize, y = acc, group = cond, color = cond)) + 
  geom_point(size = 4) + 
  scale_color_manual(values = c("coral","darkgrey")) + 
  labs(title = "medium interaction", x = "set sizes", y = "P(C)") + 
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14))

plot_lef <- ggplot(agg_checkacc[which(agg_checkacc$effectsize=="lef"),], aes(x = setsize, y = acc, group = cond, color = cond)) + 
  geom_point(size = 4) + 
  scale_color_manual(values = c("coral","darkgrey")) + 
  labs(title = "large interaction", x = "set sizes", y = "P(C)") + 
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.title = element_text(size=16),
        legend.text = element_text(size=14))


cmb_plot <- ggarrange(plot_nef + rremove("ylab") + rremove("xlab"),
                      plot_sef + rremove("ylab") + rremove("xlab"),
                      plot_mef + rremove("ylab") + rremove("xlab"),
                      plot_lef + rremove("ylab") + rremove("xlab"),
          common.legend = TRUE, legend = "right", 
          ncol = 4, nrow = 1)


annotate_figure(cmb_plot, left = textGrob("P(C)", rot = 90, gp = gpar(cex = 1.3)),
                bottom = textGrob("set sizes", gp = gpar(cex = 1.3)))

dp <- function(df){
  agg_df <- aggregate(resp ~ subnum + effectsize + setsize + cond + target, data = df, FUN = mean)
  i = length(unique(agg_df$subnum))
  dp_sp_8 = rep(NA,i)
  dp_sp_4 = rep(NA,i)
  dp_sp_2 = rep(NA,i)
  
  dp_ctrl_8 = rep(NA,i)
  dp_ctrl_4 = rep(NA,i)
  dp_ctrl_2 = rep(NA,i)
  
  for (i in 1:length(unique(agg_df$subnum))){
    s = unique(agg_df$subnum)[i]
    
    dp_sp_8[i] = qnorm(agg_df[which(agg_df$subnum==s&
                                agg_df$setsize==8&
                                agg_df$cond=="SP"&
                                agg_df$target==1),]$resp) - 
            qnorm(agg_df[which(agg_df$subnum==s&
                                 agg_df$setsize==8&
                                 agg_df$cond=="SP"&
                                 agg_df$target==0),]$resp) 
    
    dp_sp_4[i] = qnorm(agg_df[which(agg_df$subnum==s&
                                agg_df$setsize==4&
                                agg_df$cond=="SP"&
                                agg_df$target==1),]$resp) - 
            qnorm(agg_df[which(agg_df$subnum==s&
                                 agg_df$setsize==4&
                                 agg_df$cond=="SP"&
                                 agg_df$target==0),]$resp) 
    
    dp_sp_2[i] = qnorm(agg_df[which(agg_df$subnum==s&
                                agg_df$setsize==2&
                                agg_df$cond=="SP"&
                                agg_df$target==1),]$resp) - 
            qnorm(agg_df[which(agg_df$subnum==s&
                                 agg_df$setsize==2&
                                 agg_df$cond=="SP"&
                                 agg_df$target==0),]$resp) 
    
    dp_ctrl_8[i] = qnorm(agg_df[which(agg_df$subnum==s&
                                      agg_df$setsize==8&
                                      agg_df$cond=="ctrl"&
                                      agg_df$target==1),]$resp) - 
      qnorm(agg_df[which(agg_df$subnum==s&
                           agg_df$setsize==8&
                           agg_df$cond=="ctrl"&
                           agg_df$target==0),]$resp) 
    
    dp_ctrl_4[i] = qnorm(agg_df[which(agg_df$subnum==s&
                                      agg_df$setsize==4&
                                      agg_df$cond=="ctrl"&
                                      agg_df$target==1),]$resp) - 
      qnorm(agg_df[which(agg_df$subnum==s&
                           agg_df$setsize==4&
                           agg_df$cond=="ctrl"&
                           agg_df$target==0),]$resp) 
    
    dp_ctrl_2[i] = qnorm(agg_df[which(agg_df$subnum==s&
                                      agg_df$setsize==2&
                                      agg_df$cond=="ctrl"&
                                      agg_df$target==1),]$resp) - 
      qnorm(agg_df[which(agg_df$subnum==s&
                           agg_df$setsize==2&
                           agg_df$cond=="ctrl"&
                           agg_df$target==0),]$resp) 
    
  }
  
  bnft_8 = dp_sp_8 - dp_ctrl_8 
  bnft_4 = dp_sp_4 - dp_ctrl_4 
  bnft_2 = dp_sp_2 - dp_ctrl_2 
  
  test_84 = t.test(bnft_8,bnft_4,alternative="less",paired=T)
  test_42 = t.test(bnft_4,bnft_2,alternative="less",paired=T)
  
  return(c(test_84$p.value, test_42$p.value))
}

iterations = 100
all_pvalues_84 <- matrix(NA,nrow=4*iterations,ncol=5)
all_pvalues_42 <- matrix(NA,nrow=4*iterations,ncol=5)

j = 1
for (n in c(60,90,120,150)){
  for (i in 1:iterations) {
    sampled_subject = c(sample(1:300,n))
    temp_nef = all_data[which(all_data$subnum %in% sampled_subject&all_data$effectsize=="nef"),]
    temp_sef = all_data[which(all_data$subnum %in% sampled_subject&all_data$effectsize=="sef"),]
    temp_mef = all_data[which(all_data$subnum %in% sampled_subject&all_data$effectsize=="mef"),]
    temp_lef = all_data[which(all_data$subnum %in% sampled_subject&all_data$effectsize=="lef"),]
    
    pvalues_nef <- dp(temp_nef)
    pvalues_sef <- dp(temp_sef)
    pvalues_mef <- dp(temp_mef)
    pvalues_lef <- dp(temp_lef)
    
    all_pvalues_84[j,1] = n 
    all_pvalues_84[j,2] = pvalues_nef[1]
    all_pvalues_84[j,3] = pvalues_sef[1] 
    all_pvalues_84[j,4] = pvalues_mef[1]
    all_pvalues_84[j,5] = pvalues_lef[1]
    
    all_pvalues_42[j,1] = n 
    all_pvalues_42[j,2] = pvalues_nef[2]
    all_pvalues_42[j,3] = pvalues_sef[2]
    all_pvalues_42[j,4] = pvalues_mef[2]
    all_pvalues_42[j,5] = pvalues_lef[2]
    
    j = j + 1
  }
}

# write.csv(all_pvalues_84,"all_pvalues_84.csv")
# write.csv(all_pvalues_42,"all_pvalues_42.csv")

##### plot the simulated data ##### 
all_pvalues_84 <- read.csv('all_pvalues_84.csv')
all_pvalues_42 <- read.csv('all_pvalues_42.csv')

all_pvalues_84 <- data.frame(all_pvalues_84[,-c(1)])
colnames(all_pvalues_84) <- c('sample_size','nef','sef','mef','lef')
all_pvalues_84$sample_size = as.factor(all_pvalues_84$sample_size)
all_pvalues_42 <- data.frame(all_pvalues_42[,-c(1)])
colnames(all_pvalues_42) <- c('sample_size','nef','sef','mef','lef')
all_pvalues_42$sample_size = as.factor(all_pvalues_42$sample_size)

plot_1 <- ggplot(all_pvalues_84, aes(x = sample_size, y = nef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  ylim(0,1) + 
  labs(title = "set size 8 vs 4, no interaction", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==60),]$nef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==90),]$nef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==120),]$nef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==150),]$nef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")
plot_2 <- ggplot(all_pvalues_84, aes(x = sample_size, y = sef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  ylim(0,1) + 
  labs(title = "set size 8 vs 4, small interaction", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==60),]$sef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==90),]$sef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==120),]$sef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==150),]$sef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")
plot_3 <- ggplot(all_pvalues_84, aes(x = sample_size, y = mef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  ylim(0,1) + 
  labs(title = "set size 8 vs 4, medium interaction", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==60),]$mef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==90),]$mef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==120),]$mef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==150),]$mef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")
plot_4 <- ggplot(all_pvalues_84, aes(x = sample_size, y = lef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  ylim(0,1) + 
  labs(title = "set size 8 vs 4, large interaction", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==60),]$lef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==90),]$lef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==120),]$lef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_84[which(all_pvalues_84$sample_size==150),]$lef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")

ggarrange(plot_1, plot_2, plot_3, plot_4, 
          common.legend = TRUE, legend = "right", 
          ncol = 2, nrow = 2)

plot_1 <- ggplot(all_pvalues_42, aes(x = sample_size, y = nef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  labs(title = "set size 4 vs 2, no effect", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==60),]$nef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==90),]$nef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==120),]$nef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.2,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==150),]$nef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")
plot_2 <- ggplot(all_pvalues_42, aes(x = sample_size, y = sef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  labs(title = "set size 4 vs 2, small effect", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==60),]$sef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==90),]$sef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==120),]$sef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.11,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==150),]$sef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none") 
plot_3 <- ggplot(all_pvalues_42, aes(x = sample_size, y = mef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  labs(title = "set size 4 vs 2, medium effect", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==60),]$mef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==90),]$mef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==120),]$mef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.02,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==150),]$mef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")
plot_4 <- ggplot(all_pvalues_42, aes(x = sample_size, y = lef)) + 
  geom_point(size = 1, position = position_jitter(width = 0.15)) + 
  geom_hline(aes(yintercept = 0.05), color = "red") + 
  labs(title = "set size 4 vs 2, large effect", x = "sample size", y = "p-value") + 
  annotate(geom="text",x=1.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==60),]$lef<0.05),"%")) + 
  annotate(geom="text",x=2.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==90),]$lef<0.05),"%")) +
  annotate(geom="text",x=3.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==120),]$lef<0.05),"%")) +
  annotate(geom="text",x=4.4,y=0.01,color="red",
           label=paste0(100*mean(all_pvalues_42[which(all_pvalues_42$sample_size==150),]$lef<0.05),"%")) +
  theme(plot.title = element_text(size=20),
        axis.text = element_text(size=16),
        axis.title = element_text(size=20),
        legend.position = "none")

ggarrange(plot_1, plot_2, plot_3, plot_4, 
          common.legend = TRUE, legend = "right", 
          ncol = 1, nrow = 4)

## plot roc 
temp = all_pvalues_42[which(all_pvalues_42$sample_size==120),]
temp = melt(temp)

all_steps = seq(0,1,0.001)

far = rep(NA, length(all_steps))
hr_sef = rep(NA, length(all_steps))
hr_mef = rep(NA, length(all_steps))
hr_lef = rep(NA, length(all_steps))

n = 1 
for (stepsize in all_steps){
  temp$check = ifelse(temp$value < stepsize, 1, 0)
  
  all_0 = temp[which(temp$variable == 'nef'),]
  far[n] = nrow(all_0[which(all_0$check == 1),])/nrow(all_0)
  
  all_sef = temp[which(temp$variable == 'sef'),]
  hr_sef[n] = nrow(all_sef[which(all_sef$check == 1),])/nrow(all_sef)
  
  all_mef = temp[which(temp$variable == 'mef'),]
  hr_mef[n] = nrow(all_mef[which(all_mef$check == 1),])/nrow(all_mef)
  
  all_lef = temp[which(temp$variable == 'lef'),]
  hr_lef[n] = nrow(all_lef[which(all_lef$check == 1),])/nrow(all_lef)
  
  n = n + 1
}

raw_matrix_sef_all = as.data.frame(cbind(far, hr_sef))
raw_matrix_mef_all = as.data.frame(cbind(far, hr_mef))
raw_matrix_lef_all = as.data.frame(cbind(far, hr_lef))

raw_matrix_sef = raw_matrix_sef_all %>% distinct()
raw_matrix_mef = raw_matrix_mef_all%>% distinct()
raw_matrix_lef = raw_matrix_lef_all%>% distinct()

for (i in 1 : nrow(raw_matrix_sef)-1){
  raw_matrix_sef$auc[i] = (raw_matrix_sef$far[i+1] - raw_matrix_sef$far[i]) * raw_matrix_sef$hr[i+1]
}

for (i in 1 : nrow(raw_matrix_mef)-1){
  raw_matrix_mef$auc[i] = (raw_matrix_mef$far[i+1] - raw_matrix_mef$far[i]) * raw_matrix_mef$hr[i+1]
}

for (i in 1 : nrow(raw_matrix_lef)-1){
  raw_matrix_lef$auc[i] = (raw_matrix_lef$far[i+1] - raw_matrix_lef$far[i]) * raw_matrix_lef$hr[i+1]
}

plot1 <- raw_matrix_sef %>% 
  ggplot(aes(x = far, y = hr_sef)) + 
  geom_point() + 
  geom_line(size = 1.3) + 
  geom_abline(intercept = 0, slope = 1, size = 1.3, linetype = "dashed") + 
  scale_x_continuous(limits=c(0,1), expand = c(0,0)) +
  scale_y_continuous(limits=c(0,1), expand = c(0,0)) + 
  labs(title = "N = 150, set size 4 vs 2, small effect", x = "FAR", y = "HR") + 
  annotate(geom="text", x=0.75, y=0.25, label=paste0("AUC = ", toString(round(sum(raw_matrix_sef$auc),2))), 
           size = 8) + 
  theme(plot.title = element_text(size=15),
        axis.text = element_text(size=15),
        axis.title = element_text(size=15),
        legend.position = "none")

plot2 <- raw_matrix_mef %>% 
  ggplot(aes(x = far, y = hr_mef)) + 
  geom_point() + 
  geom_line(size = 1.3) + 
  geom_abline(intercept = 0, slope = 1, size = 1.3, linetype = "dashed") + 
  scale_x_continuous(limits=c(0,1), expand = c(0,0)) +
  scale_y_continuous(limits=c(0,1), expand = c(0,0)) + 
  labs(title = "N = 150, set size 4 vs 2, medium effect", x = "FAR", y = "HR") + 
  annotate(geom="text", x=0.75, y=0.25, label=paste0("AUC = ", toString(round(sum(raw_matrix_mef$auc),2))), 
           size = 8) + 
  theme(plot.title = element_text(size=15),
        axis.text = element_text(size=15),
        axis.title = element_text(size=15),
        legend.position = "none")

plot3 <- raw_matrix_lef %>% 
  ggplot(aes(x = far, y = hr_lef)) + 
  geom_point() + 
  geom_line(size = 1.3) + 
  geom_abline(intercept = 0, slope = 1, size = 1.3, linetype = "dashed") + 
  scale_x_continuous(limits=c(0,1), expand = c(0,0)) +
  scale_y_continuous(limits=c(0,1), expand = c(0,0)) + 
  labs(title = "N = 150, set size 4 vs 2, large effect", x = "FAR", y = "HR") + 
  annotate(geom="text", x=0.75, y=0.25, label=paste0("AUC = ", toString(round(sum(raw_matrix_lef$auc),2))), 
           size = 8) + 
  theme(plot.title = element_text(size=15),
        axis.text = element_text(size=15),
        axis.title = element_text(size=15),
        legend.position = "none")

ggarrange(plot1, plot2, plot3, 
          common.legend = TRUE, legend = "right", 
          ncol = 2, nrow = 2)

