# estimand-diagnostic-studies
Code for the analytical analysis to compare different strategies for handling interfering events

This project belongs to the manuscript entitled "The impact of selecting different strategies for interfering events within the estimand framework for diagnostic accuracy studies" by A Fierenz (1), O Gerke (2), A Zapf (1). 
1 Institute of Medical Biometry and Epidemiology, University Medical Center Hamburg Eppendorf, Hamburg, Germany 
2 Department of Clinical Research, University of Southern Denmark, Odense, Denmark

Author of the code: Alexander Fierenz (a.fierenz@uke.de) This project includes the code for the analytical calculation and generation of plots.

The script "Estimand_IEstrategies_indscenarios_diffpräv.R" and "Estimand_IEstrategies_indscenarios_diffsesp.R" give the code for calculating one single occurring interfering event with different strategies independent of condition or state. In "Estimand_IEstrategies_indscenarios_diffpräv.R" the estimands are calculated for different strategies, accuracy measures and prevalence. In "Estimand_IEstrategies_indscenarios_diffsesp.R" the relevent difference between the strategies (more than 10% from benchmark accuracy) is explored for sensitivity and specificity for differen benchmark accuracy.

The script "Estimand_IEstrategies_depscenarios.R" give the code for calculating the accuracy for different estimands handeld with different strategies, when the occurrance of the interfering event is dependen on either the condition or index test. All combinations between positive or negative condition and index tests were used to explore the difference analytically.

All programs produce plots and tables for illustrative purposes. All used tables and figures from the paper can be generated with this code.

This project is licensed under the GNU GENERAL PUBLIC LICENSE Version 3 License - see the LICENSE.md file for details
