CONTENTS

Code to import concentration and discharge data, run statistical tests, and plot results, as displayed in Warix et al. (2025). Climatic and anthropogenic perturbations impact stream geochemistry
S. Warix, A. Navarre-Sitchler, and K. Singha
Earth's Future. 10.1029/2025EF006512.

(1)	CQ_data_download.R
	Download concentration and discharge data from the CAMELS-chem dataset.

(2)	SMK_calc.R
	Compute the Seasonal Mann-Kendall test on C-Q data.

(3)	pet_download_calc.R
	Import downloaded PRISM and SSEBOP data from local files. Extract P and ET from watershed outlets, calculate (P-ET), and compute the Seasonal Mann-Kendall test on (P-ET).

(4) 	Silica_BatchReactor_PHREEQC.txt
	Silica batch reactor input file for PHREEQC 

(5) 	Fig1_maps.R
	Plot maps in Figure 1.

(6) 	Fig2_tau_map.R
	Plot maps illustrating tau_C and tau_Q trends in Figure 2.

(7) 	Fig3_tauC_tau_Q.R 
	Plot tau_Q vs tau_C plot in Figure 3

(8) 	Fig4_tauC_CQ.R
	Calculate C-Q slopes and compare to tau_C and plot Figure 4.

(9) 	Fig5_cluster.R
	Code for k-means clustering, associated plots, and map in Figure 5.

(10) 	Fig6_time_varying_tau.R
	Calculate time-varying tau for silica throughout CONUS, SO4 in Eastern Watersheds, and SO4 in Western Mountains and Deserts (part of figure 6).

(11) 	Fig6_BF.R
	Calculate baseflow via endmember mixing, calculate time-varying tau, and plot baseflow vs T_SO4 (part of Figure 6).

(12) 	FigS1-S6_autocorrelation.R
	Test for autocorrelation, plot figures S1-S6.

(13) 	FigS8_pet_tauc.R
	Compare tau_PET and tau_C in figure S8.
