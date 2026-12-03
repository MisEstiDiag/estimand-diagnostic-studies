## ##############################################################################################################
#
# Analysis of different strategies for interfering events within the estimand framework   
# Author: Alexander Fierenz                           
# Date: December 2026                                                             
# Purpose of program: Analysis of dependent scenarios (IE frequency dependent on condition or index test)
# Output:  Disease_status_dep_Sensitivity.pdf, Disease_status_dep_Specificity.pdf, Disease_status_dep_Score.pdf, 
#          Disease_status_dep_PPV.pdf, Disease_status_dep_NPV.pdf, Index_test_dep_Sensitivity.pdf
#          Index_test_dep_Specificity.pdf, Index_test_dep_Score.pdf, Index_test_dep_PPV.pdf,
#          Index_test_dep_NPV.pdf
#
## ##############################################################################################################


#calculation of sensitivity, specificity, overall fraction correct, positive predictive value (ppv) and negative predictive value (npv) for different estimands
#under a different combination of frequencies for occurring IEs between condition positive and negative cases or between positive and negative index tests
#with fixed values for sensitivity and specificity and a prevalence of 30%

#load library
library(tidyverse)
library(ggpubr)
library(rayshader)
library(openxlsx)

#set directory for output
setwd("~/Estimand/Simulations/Plots")


###################
#define parameters
###################

#prevalence
p <- 0.3
#benchmark sensitivity
se <- 0.8
#benchmark specificity
sp <- 0.9



#############################################################################
# Different frequency between positive and negative cases (condition dependence)
#############################################################################

#ERplus and ERminus (probability of events in positive or negative cases) used for 3-dimensional plot
ER_pl <- seq(from=0, to=1, by=0.01)   # probability of IEs in positive cases
ER_mi <- seq(from=0, to=1, by=0.01)   # probability of IEs in negative cases

E_dep <- expand.grid(ER_pl,ER_mi) %>% rename(ER_plus=Var1, ER_minus=Var2)

#V) setback strategy
E_dep$se_sb <- se - (se*E_dep$ER_plus)
E_dep$sp_sb <- sp - (sp*E_dep$ER_minus)
E_dep$ofc_sb <- p*E_dep$se_sb + (1-p)*E_dep$sp_sb
E_dep$ppv_sb <- (E_dep$se_sb*p)/(E_dep$se_sb*p+(1-E_dep$sp_sb)*(1-p))
E_dep$npv_sb <- (E_dep$sp_sb*(1-p))/(E_dep$sp_sb*(1-p)+(1-E_dep$se_sb)*p)

#IV) indicative event strategy
#IV+) event is marked as positive (ie+)
E_dep$se_iea <- (se*(1-E_dep$ER_plus)) + E_dep$ER_plus
E_dep$sp_iea <- (sp*(1-E_dep$ER_minus))
E_dep$ofc_iea <- p*E_dep$se_iea + (1-p)*E_dep$sp_iea
E_dep$ppv_iea <- (E_dep$se_iea*p)/(E_dep$se_iea*p+(1-E_dep$sp_iea)*(1-p))
E_dep$npv_iea <- (E_dep$sp_iea*(1-p))/(E_dep$sp_iea*(1-p)+(1-E_dep$se_iea)*p)

#IV-) event is marked as negative (ie-)
E_dep$se_ieb <- (se*(1-E_dep$ER_plus))
E_dep$sp_ieb <- (sp*(1-E_dep$ER_minus)) + E_dep$ER_minus
E_dep$ofc_ieb <- p*E_dep$se_ieb + (1-p)*E_dep$sp_ieb
E_dep$ppv_ieb <- (E_dep$se_ieb*p)/(E_dep$se_ieb*p+(1-E_dep$sp_ieb)*(1-p))
E_dep$npv_ieb <- (E_dep$sp_ieb*(1-p))/(E_dep$sp_ieb*(1-p)+(1-E_dep$se_ieb)*p)

#I) diagnostic policy strategy
#creates list with different influences of the event on the accuracy (not further used in this document; only one value is chosen)
se_star <- seq(from = 0.5, to = 1, by = 0.01)
sp_star <- seq(from = 0.5, to = 1, by = 0.01)

#Ia) worsening policy strategy
# sensitivity with event=0.7; specificity with event=0.8
E_dep$se_dp <- (se*(1-E_dep$ER_plus))+(se_star[21]*E_dep$ER_plus)    
E_dep$sp_dp <- (sp*(1-E_dep$ER_minus))+(sp_star[31]*E_dep$ER_minus)
E_dep$ofc_dp <- p*E_dep$se_sb + (1-p)*E_dep$sp_dp
E_dep$ppv_dp <- (E_dep$se_dp*p)/(E_dep$se_dp*p+(1-E_dep$sp_dp)*(1-p))
E_dep$npv_dp <- (E_dep$sp_dp*(1-p))/(E_dep$sp_dp*(1-p)+(1-E_dep$se_dp)*p)

#Ib) IE-driven policy strategy
#sensitivity and specificity after an IE is dependent on the outcome after this event
Pte <- 0.6                      #probability of a positive test result after an IE
E_dep$se_dp2 <- (se*(1-E_dep$ER_plus))+((Pte)*E_dep$ER_plus)
E_dep$sp_dp2 <- (sp*(1-E_dep$ER_minus))+((1-Pte)*E_dep$ER_minus)
E_dep$ofc_dp2 <- p*E_dep$se_sb + (1-p)*E_dep$sp_dp2
E_dep$ppv_dp2 <- (E_dep$se_dp2*p)/(E_dep$se_dp2*p+(1-E_dep$sp_dp2)*(1-p))
E_dep$npv_dp2 <- (E_dep$sp_dp2*(1-p))/(E_dep$sp_dp2*(1-p)+(1-E_dep$se_dp2)*p)

#II) hypothetical strategy
#IIa) known hypothetical strategy
#if an IE occurred, then the benchmark sensitivity/specificity of the test should be predicted
E_dep$se_hy1 <- se + (0*E_dep$ER_plus)   #0*E: no weight on occurring IEs
E_dep$sp_hy1 <- sp + (0*E_dep$ER_minus)
E_dep$ofc_hy1 <- p*E_dep$se_hy1 + (1-p)*E_dep$sp_hy1
E_dep$ppv_hy1 <- (E_dep$se_hy1*p)/(E_dep$se_hy1*p+(1-E_dep$sp_hy1)*(1-p))
E_dep$npv_hy1 <- (E_dep$sp_hy1*(1-p))/(E_dep$sp_hy1*(1-p)+(1-E_dep$se_hy1)*p)

#IIb) random hypothetical strategy
#if an IE occurred, then the test is uninformative for a patient (i.e., se=sp=0.5)
E_dep$se_hy2 <- (se*(1-E_dep$ER_plus))+(0.5*E_dep$ER_plus)  #0.5*E: se and sp of 0.5 is uninformative
E_dep$sp_hy2 <- (sp*(1-E_dep$ER_minus))+(0.5*E_dep$ER_minus)
E_dep$ofc_hy2 <- p*E_dep$se_hy2 + (1-p)*E_dep$sp_hy2
E_dep$ppv_hy2 <- (E_dep$se_hy2*p)/(E_dep$se_hy2*p+(1-E_dep$sp_hy2)*(1-p))
E_dep$npv_hy2 <- (E_dep$sp_hy2*(1-p))/(E_dep$sp_hy2*(1-p)+(1-E_dep$se_hy2)*p)

#IIc) prevalence hypothetical strategy
#if an IE occurred, then the result is predicted by the prevalence
E_dep$se_hy3 <- (se*(1-E_dep$ER_plus))+(p*E_dep$ER_plus)       
E_dep$sp_hy3 <- (sp*(1-E_dep$ER_minus))+((1-p)*E_dep$ER_minus)
E_dep$ofc_hy3 <- p*E_dep$se_hy3 + (1-p)*E_dep$sp_hy3
E_dep$ppv_hy3 <- (E_dep$se_hy3*p)/(E_dep$se_hy3*p+(1-E_dep$sp_hy3)*(1-p))
E_dep$npv_hy3 <- (E_dep$sp_hy3*(1-p))/(E_dep$sp_hy3*(1-p)+(1-E_dep$se_hy3)*p)

#IId) pre-test hypothetical strategy
#if an IE occurred, then the pre-test probability is the prediction
ptp <- p*se + (1-p)*(1-sp)        #probability that the test is positive in the selected population (without knowing state)
                                  #percentage of a positive results in positive cases (true positive) + percentage of a positive results in negative cases (false positive)

E_dep$se_hy4 <- (se*(1-E_dep$ER_plus))+(ptp*E_dep$ER_plus)       
E_dep$sp_hy4 <- (sp*(1-E_dep$ER_minus))+((1-ptp)*E_dep$ER_minus)
E_dep$ofc_hy4 <- p*E_dep$se_hy4 + (1-p)*E_dep$sp_hy4
E_dep$ppv_hy4 <- (E_dep$se_hy4*p)/(E_dep$se_hy4*p+(1-E_dep$sp_hy4)*(1-p))
E_dep$npv_hy4 <- (E_dep$sp_hy4*(1-p))/(E_dep$sp_hy4*(1-p)+(1-E_dep$se_hy4)*p)


#III) While under monitoring
#assumption: early terminated test leads to fewer information; this results in a slightly poorer test accuracy
#deterioration compared to benchmark accuracy is set to 0.05
diff_w <- 0.05
se_star_wum <- se-diff_w
sp_star_wum <- sp-diff_w

E_dep$se_wum <- (se*(1-E_dep$ER_plus))+(se_star_wum*E_dep$ER_plus)
E_dep$sp_wum <- (sp*(1-E_dep$ER_minus))+(sp_star_wum*E_dep$ER_minus)       
E_dep$ofc_wum <- p*E_dep$se_wum + (1-p)*E_dep$sp_wum
E_dep$ppv_wum <- (E_dep$se_wum*p)/(E_dep$se_wum*p+(1-E_dep$sp_wum)*(1-p))
E_dep$npv_wum <- (E_dep$sp_wum*(1-p))/(E_dep$sp_wum*(1-p)+(1-E_dep$se_wum)*p)

#save data table
write.xlsx(E_dep, "../Data/depscenarios_conditiondep.xlsx")

################################################
#generating 3D-plot for condition dependent IEs
################################################

mybreaks <- seq(0,3,0.5)
sc <- c("_dp","_dp2","_hy1","_hy2","_hy3","_hy4","_wum","_iea","_ieb","_sb")
Y <- list(paste0("se",sc),paste0("sp",sc),paste0("ofc",sc),paste0("ppv",sc),paste0("npv",sc))
plot_names <- c("Ia","Ib","IIa","IIb","IIc","IId","III","IV+","IV-","V")
plot_type <- c("Sensitivity","Specificity","Overall fraction correct","Positive predictive value","Negative predictive value")
plot_abr <- c("Se","Sp","OFC","PPV","NPV")
#color <- rep("Grays",5)                #black and white
#color <- rep("Zissou1",5)             #red to green
#color <- rep("YlOrRd",5)             #yellow to red
color <- rep("inferno",5)             #yellow to purple-black
lim <- rep(list(c(0,1)),5)
fig_nr <- 4

for(j in 1:length(Y)) {
  plots <- list()
  for (i in 1:length(Y[[j]])) {
    dtest <-
      ggplot(E_dep, aes(ER_plus, ER_minus, fill = !!sym((Y[[j]][i])))) +
      geom_tile() +
      scale_fill_gradientn(
        colours = hcl.colors(length(mybreaks) - 1, color[j], rev = FALSE),
        breaks = mybreaks,
        limits = lim[[j]],
        guide = guide_colorbar(
          barheight = 2,
          barwidth = 20,
          title.position="top",
          title.hjust = 0.5
        )
      ) +
      scale_x_continuous(breaks = c(0, 0.5, 1)) +
      scale_y_continuous(breaks = c(0, 0.5, 1)) +
      ggtitle(plot_names[i]) +
      xlab("Probability of IE\nin positive cases") +
      ylab("Probability of IE\nin negative cases") +
      labs(fill = plot_type[j]) +
      theme_classic() +
      theme(
        axis.text = element_text(size = 14),
        title = element_text(size = 15, face = "bold"),
        plot.title = element_text(hjust = 0.5),
        axis.title = element_text(size = 14),
        legend.title = element_text(size = 20),
        legend.text = element_text(size = 18),
        panel.border = element_rect(
          linewidth = 2,
          color = "black",
          fill = NA
        )
      )
    plots[[i]] <- dtest
    
  }
  
  #plots
  pdf(paste0("Figure",fig_nr,"_Disease_status_dep_",plot_abr[j],".pdf"),width = 18,height = 9)
  #black-white
  #pdf(paste0("Figure",fig_nr,"_Disease_status_dep_",plot_abr[j],"_bw.pdf"),width = 18,height = 9)
  
  pl <- ggarrange(plotlist = plots,nrow = 2,ncol = 5,common.legend = TRUE,legend = "bottom")
  print(pl)
  dev.off()
  fig_nr <- fig_nr + 1
}



##################################################################################
# Different frequency between positive and negative index tests (test dependence)
##################################################################################

#EIplus and EIminus (probability of events in positive or negative index tests) used for 3-dimensional plot
EI_pl <- seq(from=0, to=1, by=0.01)   # probability of IEs in positive index tests
EI_mi <- seq(from=0, to=1, by=0.01)   # probability of IEs in negative index tests

E_testdep <- expand.grid(EI_pl,EI_mi) %>% rename(EI_plus=Var1, EI_minus=Var2)

# the probability of an event in the diseased population is the probability that the test in this population is positive times the probability that the event occurs in positive tests
# plus the probability that the test result is negative in this population times the probability that the event occurs in negative results
E_testdep$ER_plus <- se*E_testdep$EI_plus + (1-se)*E_testdep$EI_minus

# the probability of a event in the healthy population is the probability that the test in this population is negative times the probability that the event occurs in negative tests
# plus the probability that the test result is positive in this population times the probability that the event occurs in positive results
E_testdep$ER_minus <- sp*E_testdep$EI_minus + (1-sp)*E_testdep$EI_plus


#V) setback strategy
E_testdep$se_sb <- se - (se*E_testdep$ER_plus)
E_testdep$sp_sb <- sp - (sp*E_testdep$ER_minus)
E_testdep$ofc_sb <- p*E_testdep$se_sb + (1-p)*E_testdep$sp_sb
E_testdep$ppv_sb <- (E_testdep$se_sb*p)/(E_testdep$se_sb*p+(1-E_testdep$sp_sb)*(1-p))
E_testdep$npv_sb <- (E_testdep$sp_sb*(1-p))/(E_testdep$sp_sb*(1-p)+(1-E_testdep$se_sb)*p)

#IV) indicative event strategy
#IV+) event is marked as positive (ie+)
E_testdep$se_iea <- (se*(1-E_testdep$ER_plus)) + E_testdep$ER_plus
E_testdep$sp_iea <- (sp*(1-E_testdep$ER_minus))
E_testdep$ofc_iea <- p*E_testdep$se_iea + (1-p)*E_testdep$sp_iea
E_testdep$ppv_iea <- (E_testdep$se_iea*p)/(E_testdep$se_iea*p+(1-E_testdep$sp_iea)*(1-p))
E_testdep$npv_iea <- (E_testdep$sp_iea*(1-p))/(E_testdep$sp_iea*(1-p)+(1-E_testdep$se_iea)*p)

#IV-) event is marked as negative (ie-)
E_testdep$se_ieb <- (se*(1-E_testdep$ER_plus))
E_testdep$sp_ieb <- (sp*(1-E_testdep$ER_minus)) + E_testdep$ER_minus
E_testdep$ofc_ieb <- p*E_testdep$se_ieb + (1-p)*E_testdep$sp_ieb
E_testdep$ppv_ieb <- (E_testdep$se_ieb*p)/(E_testdep$se_ieb*p+(1-E_testdep$sp_ieb)*(1-p))
E_testdep$npv_ieb <- (E_testdep$sp_ieb*(1-p))/(E_testdep$sp_ieb*(1-p)+(1-E_testdep$se_ieb)*p)

#I) diagnostic policy strategy
#Ia) worsening policy strategy
#sensitivity with event=0.7; specificity with event=0.8
E_testdep$se_dp <- (se*(1-E_testdep$ER_plus))+(se_star[21]*E_testdep$ER_plus)
E_testdep$sp_dp <- (sp*(1-E_testdep$ER_minus))+(sp_star[31]*E_testdep$ER_minus)
E_testdep$ofc_dp <- p*E_testdep$se_dp + (1-p)*E_testdep$sp_dp
E_testdep$ppv_dp <- (E_testdep$se_dp*p)/(E_testdep$se_dp*p+(1-E_testdep$sp_dp)*(1-p))
E_testdep$npv_dp <- (E_testdep$sp_dp*(1-p))/(E_testdep$sp_dp*(1-p)+(1-E_testdep$se_dp)*p)

#Ib) IE-driven policy strategy
#sensitivity and specificity after an IE is dependent on the outcome after this event
E_testdep$se_dp2 <- (se*(1-E_testdep$ER_plus))+((Pte)*E_testdep$ER_plus)
E_testdep$sp_dp2 <- (sp*(1-E_testdep$ER_minus))+((1-Pte)*E_testdep$ER_minus)
E_testdep$ofc_dp2 <- p*E_testdep$se_dp2 + (1-p)*E_testdep$sp_dp2
E_testdep$ppv_dp2 <- (E_testdep$se_dp2*p)/(E_testdep$se_dp2*p+(1-E_testdep$sp_dp2)*(1-p))
E_testdep$npv_dp2 <- (E_testdep$sp_dp2*(1-p))/(E_testdep$sp_dp2*(1-p)+(1-E_testdep$se_dp2)*p)

#II) hypothetical strategy
#IIa) known hypothetical strategy
#if an IE occurred, then the benchmark sensitivity/specificity of the test should be predicted
E_testdep$se_hy1 <- se + (0*E_testdep$ER_plus)   
E_testdep$sp_hy1 <- sp + (0*E_testdep$ER_minus)
E_testdep$ofc_hy1 <- p*E_testdep$se_hy1 + (1-p)*E_testdep$sp_hy1
E_testdep$ppv_hy1 <- (E_testdep$se_hy1*p)/(E_testdep$se_hy1*p+(1-E_testdep$sp_hy1)*(1-p))
E_testdep$npv_hy1 <- (E_testdep$sp_hy1*(1-p))/(E_testdep$sp_hy1*(1-p)+(1-E_testdep$se_hy1)*p)

#IIb) random hypothetical strategy
#if an IE occurred, then the test is uninformative for a patient (i.e., se=sp=0.5)
E_testdep$se_hy2 <- (se*(1-E_testdep$ER_plus))+(0.5*E_testdep$ER_plus)  
E_testdep$sp_hy2 <- (sp*(1-E_testdep$ER_minus))+(0.5*E_testdep$ER_minus)
E_testdep$ofc_hy2 <- p*E_testdep$se_hy2 + (1-p)*E_testdep$sp_hy2
E_testdep$ppv_hy2 <- (E_testdep$se_hy2*p)/(E_testdep$se_hy2*p+(1-E_testdep$sp_hy2)*(1-p))
E_testdep$npv_hy2 <- (E_testdep$sp_hy2*(1-p))/(E_testdep$sp_hy2*(1-p)+(1-E_testdep$se_hy2)*p)

#IIc) prevalence hypothetical strategy
#if an IE occurred, then the result is predicted by the prevalence
E_testdep$se_hy3 <- (se*(1-E_testdep$ER_plus))+(p*E_testdep$ER_plus)       
E_testdep$sp_hy3 <- (sp*(1-E_testdep$ER_minus))+((1-p)*E_testdep$ER_minus)
E_testdep$ofc_hy3 <- p*E_testdep$se_hy3 + (1-p)*E_testdep$sp_hy3
E_testdep$ppv_hy3 <- (E_testdep$se_hy3*p)/(E_testdep$se_hy3*p+(1-E_testdep$sp_hy3)*(1-p))
E_testdep$npv_hy3 <- (E_testdep$sp_hy3*(1-p))/(E_testdep$sp_hy3*(1-p)+(1-E_testdep$se_hy3)*p)

#IId) pre-test hypothetical strategy
#if an IE occurred, then the pre-test probability is the prediction
E_testdep$se_hy4 <- (se*(1-E_testdep$ER_plus))+(ptp*E_testdep$ER_plus)      
E_testdep$sp_hy4 <- (sp*(1-E_testdep$ER_minus))+((1-ptp)*E_testdep$ER_minus)
E_testdep$ofc_hy4 <- p*E_testdep$se_hy4 + (1-p)*E_testdep$sp_hy4
E_testdep$ppv_hy4 <- (E_testdep$se_hy4*p)/(E_testdep$se_hy4*p+(1-E_testdep$sp_hy4)*(1-p))
E_testdep$npv_hy4 <- (E_testdep$sp_hy4*(1-p))/(E_testdep$sp_hy4*(1-p)+(1-E_testdep$se_hy4)*p)

#III) While under monitoring
#assumption: early terminated test leads to fewer information; this results in a slightly poorer test accuracy
#deterioration compared to benchmark accuracy is set to 0.05
diff_w <- 0.05
se_star_wum <- se-diff_w
sp_star_wum <- sp-diff_w

E_testdep$se_wum <- (se*(1-E_testdep$ER_plus))+(se_star_wum*E_testdep$ER_plus)
E_testdep$sp_wum <- (sp*(1-E_testdep$ER_minus))+(sp_star_wum*E_testdep$ER_minus)
E_testdep$ofc_wum <- p*E_testdep$se_wum + (1-p)*E_testdep$sp_wum
E_testdep$ppv_wum <- (E_testdep$se_wum*p)/(E_testdep$se_wum*p+(1-E_testdep$sp_wum)*(1-p))
E_testdep$npv_wum <- (E_testdep$sp_wum*(1-p))/(E_testdep$sp_wum*(1-p)+(1-E_testdep$se_wum)*p)

#save data table
write.xlsx(E_testdep, "../Data/depscenarios_testdep.xlsx")

###########################################
#generating 3D-plot for test dependent IEs
###########################################

for(j in 1:length(Y)) {
  plots <- list()
  for (i in 1:length(Y[[j]])) {
    #important: use EI for x and y
    dtest <-
      ggplot(E_testdep, aes(EI_plus, EI_minus, fill = !!sym((Y[[j]][i])))) +
      geom_tile() +
      scale_fill_gradientn(
        colours = hcl.colors(length(mybreaks) - 1, color[j], rev = FALSE),
        breaks = mybreaks,
        limits = lim[[j]],
        guide = guide_colorbar(
          barheight = 2,
          barwidth = 20,
          title.position="top",
          title.hjust = 0.5
        )
      ) +
      scale_x_continuous(breaks = c(0, 0.5, 1)) +
      scale_y_continuous(breaks = c(0, 0.5, 1)) +
      ggtitle(plot_names[i]) +
      xlab("Probability of IE\nin positive index test") +
      ylab("Probability of IE\nin negative index test") +
      labs(fill = plot_type[j]) +
      theme_classic() +
      theme(
        axis.text = element_text(size = 14),
        title = element_text(size = 15, face = "bold"),
        plot.title = element_text(hjust = 0.5),
        axis.title = element_text(size = 14),
        legend.title = element_text(size = 20),
        legend.text = element_text(size = 18),
        panel.border = element_rect(
          linewidth = 2,
          color = "black",
          fill = NA
        )
      )
    plots[[i]] <- dtest
    
  }
  
  pdf(paste0("Figure",fig_nr,"_Index_test_dep_",plot_abr[j],".pdf"), width = 18, height = 9)
  #black-white
  #pdf(paste0("Figure",fig_nr,"_Index_test_dep_",plot_abr[j],"_bw.pdf"), width = 18, height = 9)
  pl <- ggarrange(plotlist = plots,nrow = 2,ncol = 5,common.legend = TRUE,legend = "bottom")
  print(pl)
  dev.off()
  fig_nr <- fig_nr + 1
}

