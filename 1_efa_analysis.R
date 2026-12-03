library(lavaan)
library(dplyr)

###GAGE Project- EFA Models
### By: Julia Porco

# Run the cleaning data file
# source("C:/Users/jporc/STA478-GAGE-Analysis/gage_data_cleaning.R")
#source("~/Desktop/GAGE-Analysis/0_cleaning.R")

# Other EFA attempts available on previous pushes.


#######EFA First attempt
# contains most indicator variables from the 4 main factors.
# exclude the participation in groups questions and other ones that didn't seem ordinal
efa_test<- efa(data = reduced_df, 
               nfactors = 4,
               ov.names =
                 c('cr_mva_opinfriend',
                   'cr_mva_opinionelder' ,
                   'cr_mva_opinionbroth' ,
                   'cr_mva_opinionsist' ,
                   "cr_mva_se_solve" ,
                   "cr_mva_se_means",
                   'cr_mva_se_goal',
                   'cr_hn_scale',
                   'cr_mva_se_event',
                   'cr_mva_se_situat',
                   'cr_mva_se_prob',
                   'cr_mva_se_calm',
                   'cr_mva_se_solut',
                   'cr_mva_se_trouble',
                   'cr_mva_se_handle', 
                   'cr_si_peopletrusted',
                   'cr_si_peoplehelp',
                   'cr_si_threaten',
                   'cr_si_othersthreaten',
                   'cr_si_trust_family',
                   'cr_si_trust_neighbor',
                   'cr_si_trust_know', 
                   'cr_si_trust_first',
                   'cr_si_trust_diffrelig', 
                   'cr_si_trust_diffnation',
                   'cr_vio_contrbeha',
                   'cr_vio_notdisc', 
                   'cr_vio_interargue',
                   'cr_vio_vioprivematt', 
                   'cr_si_togetherness',
                   'cr_si_friends', 
                   'cr_si_partsport',
                   'cr_vio_safe_friend',
                   'cr_vio_safe_neighbor',
                   'cr_vio_safe_relative',
                   'cr_vio_safe_work',  
                   'cr_vi_peer_times1',
                   'cr_vi_peer_times2',
                   'cr_vi_peer_times3',
                   'cr_vi_peer_times4',
                   'cr_vi_peer_times5',
                   'cr_vi_peer_times6', 
                   'cr_vio_home_yell',
                   'cr_vio_home_treatpoorly', 
                   'cr_vio_home_slapparent',
                   'cr_vio_home_slapbrother',
                   'cr_vio_home_fatherhit',
                   'cr_vio_home_motherbeaten', 
                   'cr_edu_abuse', 
                   'cr_edu_otherabuse',
                   'cr_edu_punish', 
                   'cr_edu_abusetell', 
                   'cr_vio_safe_home',
                   'cr_vio_safe_travelwork', 
                   'cr_vio_safe_market',
                   'cr_vio_safe_travelmarket',
                   'cr_vio_safe_waterfuel',
                   'cr_vio_safe_religious',
                   'cr_vio_safe_makani',
                   'cr_edu_trvlsafe',
                   'cr_edu_schsafe'),
               
               missing = "pairwise", 
               ordered = T)

summary(efa_test, fit.measures = T)

#REVISION: extracting eigenvalues
efa_cors<- lavInspect(efa_test[[1]], "cor.lv")
efa_cors
efa_eig<- eigen(tenthcfa_cors)

efa_eig$values
efa_eig$vectors

###Adjust CFA model based on standardized loadings here.

## Obtaining standardized factors

standardizedSolution(efa_test) %>%
  filter(op == "=~") %>%
  group_by(lhs) %>%
  summarise(
    n_indicators = n(),
    minimum_loading = min(est.std, na.rm = TRUE),
    maximum_loading = max(est.std, na.rm = TRUE),
    loading_range = sprintf(
      "%.2f–%.2f",
      minimum_loading,
      maximum_loading
    ),
    .groups = "drop"
  )



