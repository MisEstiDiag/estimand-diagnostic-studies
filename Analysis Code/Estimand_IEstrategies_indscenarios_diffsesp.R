## ##########################################################################################
#
# Analysis of different strategies for interfering events within the estimand framework   
# Author: Alexander Fierenz                           
# Date: December 2026                                                             
# Purpose of program: Analysis when the difference in strategies becomes relevant 
# Output: Figure3_SeSp_delta10.pdf, SuppTable2_ierelev.docx
#
## ##########################################################################################


#calculation of the percentage at which the difference between strategies becomes important
#for sensitivity and specificity with different benchmark sensitivity/specificity
#and a prevalence of 30%

#load libraries
library(tidyverse)
library(ggpubr)
library(flextable)
library(officer)
library(openxlsx)

#set directory for output
setwd("~/Estimand/Simulations/Plots")

###################
#define parameters
###################

#prevalence
p <- 0.3
#benchmark sensitivity [0.60, 0.61, 0.62,..., 1.00]
se <- seq(0.6,1,0.01)
#benchmark specificity [0.60, 0.61, 0.62,..., 1.00]
sp <- seq(0.6,1,0.01)
#probability of the occurrence of the interfering event (IE) [0.00, 0.01, 0.02,..., 1.00]
E <- seq(from=0, to=1, by=0.01)

#list of lower and upper limits of sensitivity and specificity 
#at which the deviation from the benchmark accuracy (without IEs) exceeds 10%
limse <- list(se-se*0.1,se+se*0.1)
limsp <- list(sp-sp*0.1,sp+sp*0.1)

#initialise lists to save data
st_list <- c("sb","iea","ieb","dp","dp2","hy1","hy2","hy3","hy4","wum")     #list of strategies
lisper <- matrix(c(rep(0,20)),nrow=2)                                       #list for minimum sensitivity and specificity per strategy for one loop
ieper <- data.frame()                                                       #combined list of all different benchmark sensitivities and specificities


#####################
#calculate estimands
#####################

for(i in 1:length(se)) {
  
  #V) setback strategy
  se_sb <- se[i] - (se[i] * E)
  sp_sb <- sp[i] - (sp[i] * E)
  
  #IV) indicative event strategy
  #IV+) Event is marked as positive (ie+)
  se_iea <- (se[i] * (1 - E)) + E
  sp_iea <- (sp[i] * (1 - E))
  
  #IV-) Event is marked as negative (ie-)
  se_ieb <- (se[i] * (1 - E))
  sp_ieb <- (sp[i] * (1 - E)) + E
  
  #I) diagnostic policy strategy
  #Ia) worsening policy strategy
  #deterioration compared to benchmark accuracy is set to 0.1
  se_dp <- (se[i] * (1 - E)) + ((se[i]-0.1) * E)
  sp_dp <- (sp[i] * (1 - E)) + ((sp[i]-0.1) * E)
  
  #Ib) IE-driven policy strategy
  #sensitivity and specificity after an IE is dependent on the outcome after this event
  Pte <- 0.6                      #probability of a positive test result after an IE
  se_dp2 <- (se[i]*(1-E))+(Pte*E)
  sp_dp2 <- (sp[i]*(1-E))+((1-Pte)*E)
  
  #II) hypothetical strategy
  #IIa) known hypothetical strategy
  #if an IE occurred, then the benchmark sensitivity/specificity of the test should be predicted
  se_hy1 <- se[i] + (0 * E)   #0*E: no weight on occurring IEs
  sp_hy1 <- sp[i] + (0 * E)
  
  #IIb) random hypothetical strategy
  #if an IE occurred, then the test is uninformative for a patient (i.e., se=sp=0.5)
  se_hy2 <- (se[i] * (1 - E)) + (0.5 * E)  #0.5*E: se and sp of 0.5 is uninformative
  sp_hy2 <- (sp[i] * (1 - E)) + (0.5 * E)
  
  #IIc) prevalence hypothetical strategy
  #if an IE occurred, then the result is predicted by the prevalence
  se_hy3 <- (se[i] * (1 - E)) + (p * E)       
  sp_hy3 <- (sp[i] * (1 - E)) + ((1 - p) * E)
  
  #IId) pre-test hypothetical strategy
  #if an IE occurred, then the pre-test probability is the prediction
  ptp <- p * se[i] + (1 - p) * (1 - sp[i])       #probability that the test is positive in the selected population (without knowing state)
                                                 #percentage of a positive results in positive cases (true positive) + percentage of a positive results in negative cases (false positive)
  
  se_hy4 <- (se[i] * (1 - E)) + (ptp * E)       
  sp_hy4 <- (sp[i] * (1 - E)) + ((1 - ptp) * E)
  
  #III) While under monitoring
  #assumption: early terminated test leads to fewer information; this results in a slightly poorer test accuracy
  #deterioration compared to benchmark accuracy is set to 0.05
  diff_w <- 0.05
  se_star_wum <- se[i] - diff_w
  sp_star_wum <- sp[i] - diff_w
  
  se_wum <- (se[i] * (1 - E)) + (se_star_wum * E)
  sp_wum <- (sp[i] * (1 - E)) + (sp_star_wum * E)

  #combine sensitivity, specificity
  sb <- c(se_sb, sp_sb)
  iea <- c(se_iea, sp_iea)
  ieb <- c(se_ieb, sp_ieb)
  dp <- c(se_dp, sp_dp)
  dp2 <- c(se_dp2, sp_dp2)
  hy1 <- c(se_hy1, sp_hy1)
  hy2 <- c(se_hy2, sp_hy2)
  hy3 <- c(se_hy3, sp_hy3)
  hy4 <- c(se_hy4, sp_hy4)
  wum <- c(se_wum, sp_wum)
  
  
  #grafics
  results_sesp <-
    data.frame(
      "E" = rep(E, 2),
      "p" = p,
      "sb" = sb,
      "iea" = iea,
      "ieb" = ieb,
      "dp" = dp,
      "dp2" = dp2,
      "hy1" = hy1,
      "hy2" = hy2,
      "hy3" = hy3,
      "hy4" = hy4,
      "wum" = wum,
      "accuracy" = c(rep("se", length(E)), rep("sp", length(E)))
    )
  for (j in 1:length(st_list)) {
    lisper[1,j] <- results_sesp %>% filter(accuracy == "se") %>% filter(!!sym(st_list[j]) < limse[[1]][i] | !!sym(st_list[j]) > limse[[2]][i]) %>% summarise(min = min(E)) %>% as.numeric()
    lisper[2,j] <- results_sesp %>% filter(accuracy == "sp") %>% filter(!!sym(st_list[j]) < limsp[[1]][i] | !!sym(st_list[j]) > limsp[[2]][i]) %>% summarise(min = min(E)) %>% as.numeric()
  }
  tmp_ieper <- data.frame("se"=lisper[1,],"sp"=lisper[2,],"benchmark"=se[i],"strategy"=st_list)
  ieper <- rbind(ieper, tmp_ieper)
}

#replace Inf with na
inf_to_na <- function(df){
  df[] <- lapply(df, function(cl){
    cl[is.infinite(cl)] <- "No relevent difference"
  return(cl)
  })
  return(df)
}
ieper2 <- inf_to_na(ieper)

#save data table
write.xlsx(ieper2, "../Data/indscenarios_diffsesp.xlsx")

###############################################
#create numeric tables for specific data points
###############################################

ieper <- ieper %>% mutate(strategy=factor(strategy, levels=c("dp","dp2","hy1","hy2","hy3","hy4","wum","iea","ieb","sb"), labels=c("Ia","Ib","IIa","IIb","IIc","IId","III","IV+","IV-","V"))) %>% arrange(strategy)

ieper <- ieper %>% arrange(strategy)
table_res <- ieper %>% filter((as.numeric(as.character(benchmark))*100)%%5==0) %>% flextable() %>%     #filter benchmark in 0.05 steps
  theme_zebra() %>% autofit()
doc <- read_docx()
doc <- body_add_flextable(doc,table_res)
print(doc, target = "SuppTable2_ierelev.docx")



#################################################
#generating plot for sensitivity and specificity
#################################################

#generate plot for sensitivity
plot_se <- ggplot(ieper, aes(x=value, y=se, color=strategy, linetype=strategy)) +
  geom_line(linewidth = 1.3)+
  ggtitle(" ")+
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.2,0.4,0.6,0.8,1))+
  ylab("Percentage of IEs")+
  xlab("Benchmark sensitivity")+
  labs(color="Strategy", linetype="Strategy")+
  scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
  scale_linetype_manual(values=c("solid","solid","solid","solid","solid","solid","dashed","solid","solid","dashed"))+#, labels=C("diagnostic policy1","diagnostic policy2", "hypothetical 1","hypothetical 2", "hypothetical 3","hypothetical 4", "indicative event 1", "indicative event 2", "setback", "while under monitoring"))+
  theme_classic()+theme(title = element_text(size=27), axis.title = element_text(size=35),
                        axis.text = element_text(size=32), legend.text = element_text(size=32),
                        legend.title = element_text(size=35), legend.position = "bottom",legend.key.width = unit(2, "cm"))


#generate plot for specificity
plot_sp <- ggplot(ieper, aes(x=value, y=sp, color=strategy, linetype=strategy)) +
  geom_line(linewidth = 1.3)+
  ggtitle(" ")+
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.2,0.4,0.6,0.8,1))+
  ylab("Percentage of IEs")+
  xlab("Benchmark specificity")+
  labs(color="Strategy", linetype="Strategy")+
  scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
  scale_linetype_manual(values=c("solid","solid","solid","solid","solid","solid","dashed","solid","solid","dashed"))+
  theme_classic()+theme(title = element_text(size=27), axis.title = element_text(size=35),
                        axis.text = element_text(size=32), legend.text = element_text(size=32),
                        legend.title = element_text(size=35), legend.position = "bottom",legend.key.width = unit(2, "cm"))


#combine both plots
pdf("Figure3_SeSp_delta10.pdf", width=16, height=8)
ggarrange(plot_se,plot_sp,nrow=1,ncol=2, common.legend=TRUE, legend="bottom",labels="AUTO",font.label = list(size = 40, color = "black", face = "bold", family = NULL))
dev.off()
