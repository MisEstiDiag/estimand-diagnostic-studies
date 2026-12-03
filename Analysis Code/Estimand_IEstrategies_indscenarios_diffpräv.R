## #######################################################################################################################
#
# Analysis of different strategies for interfering events within the estimand framework   
# Author: Alexander Fierenz                           
# Date: December 2026                                                             
# Purpose of program: Analysis of different strategies with changing prevalence 
# Output: Figure1_SeSpOFC.pdf, Figure2_PPVNPV.pdf, SuppTable1_ie02.docx
#
## #######################################################################################################################


#calculation of sensitivity, specificity, overall fraction correct (ofc), positive predictive value (ppv) and negative predictive value (npv) for different estimands
#with fixed values for sensitivity (80%) and specificity (90%) of the test and different prevalence (10%, 30%, 50% and 70%)

#load libraries
library(tidyverse)
library(ggpubr)
library(flextable)
library(grid)
library(officer)
library(openxlsx)

#set directory for output
setwd("~/Estimand/Simulations/Plots")


##################
#define parameters
##################


#prevalence
p <- c(0.1,0.3,0.5,0.7)
#benchmark sensitivity
se <- 0.8
#benchmark specificity
sp <- 0.9
#probability of the occurrence of the interfering event (IE) [0.00, 0.01, 0.02,..., 1.00]
E <- seq(from=0, to=1, by=0.01)

#initialize lists to save data
outdata <- list()       #data table for results (long-format)
ptp <- vector()         #values for pre-test probability
table_acc <- list()     #data table for results (wide-format)



#################################################################################################
#calculate sensitivity, specificity, overall fraction correct, 
#positive predictive value, and negative predictive value for all strategies for each prevalence
#################################################################################################

for(i in 1:length(p)) {
  
  #V) setback strategy
  se_sb <- se - (se * E)
  sp_sb <- sp - (sp * E)
  ofc_sb <- p[i] * se_sb + (1-p[i]) * sp_sb
  ppv_sb <- (se_sb*p[i])/(se_sb*p[i]+(1-sp_sb)*(1-p[i]))
  npv_sb <- (sp_sb*(1-p[i]))/(sp_sb*(1-p[i])+(1-se_sb)*p[i])
  
  #IV) indicative event strategy
  #IV+) Event is marked as positive (ie+)
  se_iea <- (se * (1 - E)) + E
  sp_iea <- (sp * (1 - E))
  ofc_iea <- p[i] * se_iea + (1-p[i]) * sp_iea
  ppv_iea <- (se_iea*p[i])/(se_iea*p[i]+(1-sp_iea)*(1-p[i]))
  npv_iea <- (sp_iea*(1-p[i]))/(sp_iea*(1-p[i])+(1-se_iea)*p[i])
  
  #IV-) Event is marked as negative (ie-)
  se_ieb <- (se * (1 - E))
  sp_ieb <- (sp * (1 - E)) + E
  ofc_ieb <- p[i] * se_ieb + (1-p[i]) * sp_ieb
  ppv_ieb <- (se_ieb*p[i])/(se_ieb*p[i]+(1-sp_ieb)*(1-p[i]))
  npv_ieb <- (sp_ieb*(1-p[i]))/(sp_ieb*(1-p[i])+(1-se_ieb)*p[i])
  
  #I) diagnostic policy strategy
  #creates list with different influences of the event on the accuracy (not further used in this document; only one value is chosen)
  se_star <- seq(from = 0.5, to = 1, by = 0.01)
  sp_star <- seq(from = 0.5, to = 1, by = 0.01)
  
  #Ia) worsening policy strategy
  #sensitivity with event=0.7; specificity with event=0.8
  se_dp <- (se * (1 - E)) + (se_star[21] * E)
  sp_dp <- (sp * (1 - E)) + (sp_star[31] * E)
  ofc_dp <- p[i] * se_dp + (1-p[i]) * sp_dp
  ppv_dp <- (se_dp*p[i])/(se_dp*p[i]+(1-sp_dp)*(1-p[i]))
  npv_dp <- (sp_dp*(1-p[i]))/(sp_dp*(1-p[i])+(1-se_dp)*p[i])
  
  #Ib) IE-driven policy strategy
  #sensitivity and specificity after an IE is dependent on the outcome after this event
  Pte <- 0.6                      #probability of a positive test result after an IE
  se_dp2 <- (se*(1-E))+((Pte)*E)
  sp_dp2 <- (sp*(1-E))+((1-Pte)*E)
  ofc_dp2 <- p[i] * se_dp2 + (1-p[i]) * sp_dp2
  ppv_dp2 <- (se_dp2*p[i])/(se_dp2*p[i]+(1-sp_dp2)*(1-p[i]))
  npv_dp2 <- (sp_dp2*(1-p[i]))/(sp_dp2*(1-p[i])+(1-se_dp2)*p[i])

  #II) hypothetical strategy
  #IIa) known hypothetical strategy
  #if an IE occurred, then the benchmark sensitivity/specificity of the test should be predicted
  se_hy1 <- se + (0 * E)   #0*E: no weight on occurring IEs
  sp_hy1 <- sp + (0 * E)
  ofc_hy1 <- p[i] * se_hy1 + (1-p[i]) * sp_hy1
  ppv_hy1 <- (se_hy1*p[i])/(se_hy1*p[i]+(1-sp_hy1)*(1-p[i]))
  npv_hy1 <- (sp_hy1*(1-p[i]))/(sp_hy1*(1-p[i])+(1-se_hy1)*p[i])
  
  #IIb) random hypothetical strategy
  #if an IE occurred, then the test is uninformative for a patient (i.e., se=sp=0.5)
  se_hy2 <- (se * (1 - E)) + (0.5 * E)  #0.5*E: se and sp of 0.5 is uninformative
  sp_hy2 <- (sp * (1 - E)) + (0.5 * E)
  ofc_hy2 <- p[i] * se_hy2 + (1-p[i]) * sp_hy2
  ppv_hy2 <- (se_hy2*p[i])/(se_hy2*p[i]+(1-sp_hy2)*(1-p[i]))
  npv_hy2 <- (sp_hy2*(1-p[i]))/(sp_hy2*(1-p[i])+(1-se_hy2)*p[i])
  
  #IIc) prevalence hypothetical strategy
  #if an IE occurred, then the result is predicted by the prevalence
  se_hy3 <- (se * (1 - E)) + (p[i] * E)       
  sp_hy3 <- (sp * (1 - E)) + ((1 - p[i]) * E)
  ofc_hy3 <- p[i] * se_hy3 + (1-p[i]) * sp_hy3
  ppv_hy3 <- (se_hy3*p[i])/(se_hy3*p[i]+(1-sp_hy3)*(1-p[i]))
  npv_hy3 <- (sp_hy3*(1-p[i]))/(sp_hy3*(1-p[i])+(1-se_hy3)*p[i])
  
  #IId) pre-test hypothetical strategy
  #if an IE occurred, then the pre-test probability is the prediction
  ptp[i] <- p[i] * se + (1 - p[i]) * (1 - sp)       #probability that the test is positive in the selected population (without knowing true state)
                                                    #percentage of a positive results in positive cases (true positive) + percentage of a positive results in negative cases (false positive)
  
  se_hy4 <- (se * (1 - E)) + (ptp[i] * E)       
  sp_hy4 <- (sp * (1 - E)) + ((1 - ptp[i]) * E)
  ofc_hy4 <- p[i] * se_hy4 + (1-p[i]) * sp_hy4
  ppv_hy4 <- (se_hy4*p[i])/(se_hy4*p[i]+(1-sp_hy4)*(1-p[i]))
  npv_hy4 <- (sp_hy4*(1-p[i]))/(sp_hy4*(1-p[i])+(1-se_hy4)*p[i])
  
  
  #III) While under monitoring
  #assumption: early terminated test leads to fewer information; this results in a slightly poorer test accuracy
  #deterioration compared to benchmark accuracy is set to 0.05
  diff_w <- 0.05
  se_star_wum <- se - diff_w
  sp_star_wum <- sp - diff_w
  
  se_wum <- (se * (1 - E)) + (se_star_wum * E)
  sp_wum <- (sp * (1 - E)) + (sp_star_wum * E)
  ofc_wum <- p[i] * se_wum + (1-p[i]) * sp_wum
  ppv_wum <- (se_wum*p[i])/(se_wum*p[i]+(1-sp_wum)*(1-p[i]))
  npv_wum <- (sp_wum*(1-p[i]))/(sp_wum*(1-p[i])+(1-se_wum)*p[i])  
  
  #combine sensitivity, specificity, overall fraction correct, npv and ppv
  sb <- c(se_sb, sp_sb, ofc_sb, ppv_sb, npv_sb)
  iea <- c(se_iea, sp_iea, ofc_iea, ppv_iea, npv_iea)
  ieb <- c(se_ieb, sp_ieb, ofc_ieb, ppv_ieb, npv_ieb)
  dp <- c(se_dp, sp_dp, ofc_dp, ppv_dp, npv_dp)
  dp2 <- c(se_dp2, sp_dp2, ofc_dp2, ppv_dp2, npv_dp2)
  hy1 <- c(se_hy1, sp_hy1, ofc_hy1, ppv_hy1, npv_hy1)
  hy2 <- c(se_hy2, sp_hy2, ofc_hy2, ppv_hy2, npv_hy2)
  hy3 <- c(se_hy3, sp_hy3, ofc_hy3, ppv_hy3, npv_hy3)
  hy4 <- c(se_hy4, sp_hy4, ofc_hy4, ppv_hy4, npv_hy4)
  wum <- c(se_wum, sp_wum, ofc_wum, ppv_wum, npv_wum)
  
  
  #save results in list of tables in long and wide format
  results_sesp <-
    data.frame(
      "E" = rep(E, 5),
      "p" = p[i],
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
      "accuracy" = c(rep("se", length(E)), rep("sp", length(E)),rep("ofc",length(E)),rep("ppv", length(E)),rep("npv", length(E)))
    )
  results_sesp2 <-
    results_sesp %>% pivot_longer(
      cols = c(sb, iea, ieb, dp, dp2, hy1, hy2, hy3, hy4, wum),
      names_to = 'group',
      values_to = 'value'
    )
  table_acc[[i]] <- results_sesp %>% rename("Ia"="dp","Ib"="dp2","IIa"="hy1","IIb"="hy2","IIc"="hy3","IId"="hy4","III"="wum","IV+"="iea","IV-"="ieb","V"="sb")
  results_sesp2 <- results_sesp2 %>% mutate(group=factor(group, levels=c("dp","dp2","hy1","hy2","hy3","hy4","wum","iea","ieb","sb"), labels=c("Ia","Ib","IIa","IIb","IIc","IId","III","IV+","IV-","V"))) %>% arrange(group)
  outdata[[i]] <- results_sesp2 
}

#save data table
workb <- createWorkbook()
for(i in 1:length(table_acc)){
  sh_name <- paste0("Prevalence=",p[i])
  addWorksheet(workb, sh_name)
  writeData(workb, sheet = sh_name, x = table_acc[[i]])
}
saveWorkbook(workb, "../Data/indscenarios_diffprev.xlsx", overwrite = TRUE)


#####################################################################################
#generating plot for sensitivity, specificity, overall fraction correct, ppv and npv
#####################################################################################

#initialise lists for saving plots
plotlist_se <- list()
plotlist_sp <- list()
plotlist_ofc <- list()
plotlist_ppv <- list()
plotlist_npv <- list()

#generate plots
#Sensitivity = 0.8, Specificity = 0.9, Prevalence = c(0.1,0.3,0.5,0.7), Pre-test = c(0.17,0.31,0.45,0.59)
for(i in 1:4) {
  #plots for sensitivity
    pl <-
      ggplot(outdata[[i]] %>% filter(accuracy == "se"), aes(x = E, y = value)) + 
      geom_line(aes(color = group, linetype = group), linewidth = 2) +
      ylim(c(0, 1)) +
      ylab("Sensitivity")+
      xlab("Probability of IE")+
      labs(color="Strategy", linetype="Strategy")+
      scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
      scale_linetype_manual(values=c(2,5,1,4,6,3,5,6,4,3))+
      geom_hline(yintercept = 0.5) +
      theme_classic() + theme(title = element_text(size=40), axis.title = element_text(size=32),
                              axis.text = element_text(size=28), legend.text = element_text(size=42),
                              legend.title = element_text(size=45), legend.key.width = unit(2, "cm"))
  plotlist_se[[i]] <- pl
 
  #plots for specificity
    pl <-
      ggplot(outdata[[i]] %>% filter(accuracy == "sp"), aes(x = E, y = value)) + 
      geom_line(aes(color = group, linetype = group), linewidth = 2) +
      ylim(c(0, 1)) +
      ylab("Specificity")+
      xlab("Probability of IE")+
      labs(color="Strategy", linetype="Strategy")+
      scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
      scale_linetype_manual(values=c(2,5,1,4,6,3,5,6,4,3))+
      geom_hline(yintercept = 0.5) +
      theme_classic() + theme(title = element_text(size=40), axis.title = element_text(size=32),
                              axis.text = element_text(size=28), legend.text = element_text(size=43),
                              legend.title = element_text(size=45), legend.key.width = unit(2, "cm"))
  plotlist_sp[[i]] <- pl
  
  
  #plots for overall fraction correct
  pl <-
    ggplot(outdata[[i]] %>% filter(accuracy == "ofc"), aes(x = E, y = value)) + 
    geom_line(aes(color = group, linetype = group), linewidth = 2) +
    ylim(c(0, 1)) +
    ylab("Overall fraction correct")+
    xlab("Probability of IE")+
    labs(color="Strategy", linetype="Strategy")+
    scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
    scale_linetype_manual(values=c(2,5,1,4,6,3,5,6,4,3))+
    geom_hline(yintercept = 0.5) +
    theme_classic() + theme(title = element_text(size=40), axis.title = element_text(size=32),
                            axis.text = element_text(size=28), legend.text = element_text(size=42),
                            legend.title = element_text(size=45), legend.key.width = unit(2, "cm"))
  plotlist_ofc[[i]] <- pl
  
  #plots for positive predictive values
    pl <-
      ggplot(outdata[[i]] %>% filter(accuracy == "ppv"), aes(x = E, y = value)) + 
      geom_line(aes(color = group, linetype = group), linewidth = 1.5) +
      ylim(c(0, 1)) +
      ylab("PPV")+
      xlab("Probability of IE")+
      labs(color="Strategy", linetype="Strategy")+
      scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
      scale_linetype_manual(values=c(2,5,1,4,6,3,5,6,4,3))+
      geom_hline(yintercept = 0.5) +
      theme_classic() + theme(title = element_text(size=27), axis.title = element_text(size=25),
                              axis.text = element_text(size=23), legend.text = element_text(size=23),
                              legend.title = element_text(size=25),legend.key.width = unit(2, "cm"))
  plotlist_ppv[[i]] <- pl
  
  #plots for negative predictive values
    pl <-
      ggplot(outdata[[i]] %>% filter(accuracy == "npv"), aes(x = E, y = value)) + 
      geom_line(aes(color = group, linetype = group), linewidth = 1.5) +
      ylim(c(0, 1)) +
      ylab("NPV")+
      xlab("Probability of IE")+
      labs(color="Strategy", linetype="Strategy")+
      scale_color_manual(values=c("#CD2626","#D89000","#9ACD32","#39B600","#00BF7D","#00BFC4","#9590FF","#1000CD","#1E90FF","#FF1493"))+
      scale_linetype_manual(values=c(2,5,1,4,6,3,5,6,4,3))+
      geom_hline(yintercept = 0.5) +
      theme_classic() + theme(title = element_text(size=27), axis.title = element_text(size=25),
                              axis.text = element_text(size=23), legend.text = element_text(size=23),
                              legend.title = element_text(size=25),legend.key.width = unit(2, "cm"))
  plotlist_npv[[i]] <- pl
}

pdf("Figure1_SeSpOFC.pdf", width=24, height=30)
stack <- ggarrange(plotlist_se[[1]],plotlist_se[[2]],plotlist_se[[3]],plotlist_se[[4]],plotlist_sp[[1]],plotlist_sp[[2]],plotlist_sp[[3]],plotlist_sp[[4]],
          plotlist_ofc[[1]],plotlist_ofc[[2]],plotlist_ofc[[3]],plotlist_ofc[[4]],nrow=4,ncol=3, common.legend=TRUE, legend="bottom", byrow=FALSE, labels=c("A","B","C","D","","","","","","","",""),font.label = list(size = 35, color = "black", face = "bold", family = NULL), label.y = 0.1)
stack_grob <- ggplotGrob(stack)
grid.newpage()
grid.draw(stack_grob)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(1/4*0.954+0.046, 1/4*0.954+0.046), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(2/4*0.954+0.046, 2/4*0.954+0.046), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(3/4*0.954+0.046, 3/4*0.954+0.046), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(0/4*0.954+0.046, 0/4*0.954+0.046), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
dev.off()

pdf("Figure2_PPVNPV.pdf", width=16, height=30)
stack <- ggarrange(plotlist_ppv[[1]],plotlist_ppv[[2]],plotlist_ppv[[3]],plotlist_ppv[[4]],plotlist_npv[[1]],plotlist_npv[[2]],plotlist_npv[[3]],plotlist_npv[[4]],
                   nrow=4,ncol=2, common.legend=TRUE, legend="bottom", byrow=FALSE, labels=c("A","B","C","D","","","",""),font.label = list(size = 35, color = "black", face = "bold", family = NULL), label.y = 0.1)
stack_grob <- ggplotGrob(stack)
grid.newpage()
grid.draw(stack_grob)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(1/4*0.971+0.029, 1/4*0.971+0.029), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(2/4*0.971+0.029, 2/4*0.971+0.029), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(3/4*0.971+0.029, 3/4*0.971+0.029), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
grid.lines(
  x = unit(c(0, 1), "npc"),
  y = unit(c(0/4*0.971+0.029, 0/4*0.971+0.029), "npc"),
  gp = gpar(col = "black", lwd = 4)
)
dev.off()


###############################################
#create numeric tables for specific data points
###############################################

#filter a table for all accuracy measures at a probability of IE = 0.2
filt <- 0.2                                  #probability of occurring IEs
full_table <- do.call("rbind",table_acc) %>% select(p,Ia,Ib,IIa,IIb,IIc,IId,III,'IV+','IV-',V,E,accuracy)
acc_filt <- c("se","sp","ofc","ppv","npv")
caption_ls <- c("Sensitivity", "Specificity","Overall fraction correct","Positive predictive value","Negative predictive value")


doc <- read_docx()
for(j in 1:5) {
  data_tab <-
    full_table %>% filter(E == filt & accuracy == sym(acc_filt[j])) %>% select(-c(E, accuracy))
  
  table_res <- data_tab %>% flextable() %>% colformat_double(digits=3) %>% 
    theme_zebra() %>% set_caption(caption_ls[j]) %>% width(width=0.65) %>%
    add_footer_lines(paste0("Probability of IEs = ", filt))
  doc <- body_add_flextable(doc, table_res)
}
print(doc, target = "SuppTable1_ie02.docx")

