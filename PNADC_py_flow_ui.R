######################################## Libraries #####################################################################

library(zoo)
library(tidyverse)
library(data.table)
library(modelsummary)
library(pdftools)
library(ggplot2)
library(tibble)
library(tidyverse)
library(expm)


##################################### Paths ############################################################################

path_work = "mv"  

if (path_work == "yes") {
  
  base_load  = "C:/Users/caiorcb1/OneDrive - Insper/Pesquisa/PNADC_py"
  base_save  = "C:/Users/caiorcb1/OneDrive - Insper/Pesquisa/PNADC_py/Paper_ui"
  setwd(base_save)
  
} else if (path_work == "no") {
  
  base_load  = "D:/OneDrive - Insper/Pesquisa/PNADC_py"
  base_save  = "D:/OneDrive - Insper/Pesquisa/PNADC_py/Paper_ui"
  setwd(base_save)
  
} else if (path_work == "mv") {
  
  base_load  = "C:/Users/caiorcb/OneDrive - Insper/Pesquisa/PNADC_py"
  base_save  = "C:/Users/caiorcb/OneDrive - Insper/Pesquisa/PNADC_py/Paper_ui"
  setwd(base_save)
  
} else {
  stop("path_work must be 'yes' or 'no' or 'mv'")
}
gc()

##################################### Database Loading #################################################################

pnadc_q_pd = readRDS(file = file.path(base_load, "pnadc_py_base.rds"))
gc()


################################################ Creating some variables and deleting others (PBF, UI, hours and BPC) #####################################


pnadc_q_pd = pnadc_q_pd |>
  mutate(ui_main = case_when(
    ui %in% 1 | ui_two %in% 1 ~ 1L,   
    ui_two %in% 2             ~ 0L,   
    TRUE                      ~ NA_integer_)) %>%  
  select(-c(ui, ui_two))
gc()


# pnadc_q_pd = pnadc_q_pd |>
#   mutate(bpc_main = case_when(
#     bpc %in% 1 | bpc_two %in% 1 ~ 1L,  
#     bpc_two %in% 2              ~ 0L,   
#     TRUE                        ~ NA_integer_)) %>%  
#   select(-c(bpc, bpc_two))
# gc()
# 
# 
# pnadc_q_pd = pnadc_q_pd |>
#   mutate(othesoci_main = case_when(
#     othesoci     %in% 1 | othesoci_two %in% 1 ~ 1L,  
#     othesoci_two %in% 2                       ~ 0L,   
#     TRUE                                      ~ NA_integer_)) %>%  
#   select(-c(othesoci, othesoci_two))
# gc()


pnadc_q_pd = pnadc_q_pd |>
  mutate(ui_value_main       = coalesce(ui_value,  ui_value_two),
         bpc_value_main      = coalesce(bpc_value, bpc_value_two),
         othesoci_value_main = coalesce(othesoci_value, othesoci_value_two)) %>% 
  select(-c(ui_value,  
            ui_value_two, 
            bpc_value, 
            bpc_value_two, 
            othesoci_value, 
            othesoci_value_two,
            othesoci,
            othesoci_two,
            bpc,
            bpc_two,
            bpc_value_main,
            othesoci_value_main))
gc()


pnadc_q_pd = pnadc_q_pd |> 
  mutate(hours_main_e = coalesce(hours_main_e_one, hours_main_e_two)) %>% 
  select(-c(hours_main_e_one, 
            hours_main_e_two))
gc()


######################################### Creating some variables about formal and informal employment (by CNPJ and social security) ########################################


pnadc_q_pd = pnadc_q_pd |>
  mutate(laborforce = case_when(labor_force == 1 ~ 1L,
                                labor_force == 2 ~ 0L, TRUE ~ NA_integer_),
         occupied   = case_when(unemp == 1 ~ 1L,
                                unemp == 2 ~ 0L, TRUE ~ NA_integer_),
         unempl     = case_when(unemp == 2 ~ 1L,
                                unemp == 1 ~ 0L, TRUE ~ NA_integer_),
         informal   = case_when(unemp == 1 & (    coalesce(priv_inf            == 1, FALSE) |
                                                    coalesce(empdom_inf          == 1, FALSE) |
                                                    coalesce(emppub_inf          == 1, FALSE) |
                                                    coalesce(selfemp_inf_cnpj    == 1, FALSE) ) ~ 1L, 
                                unemp == 1 ~ 0L, TRUE ~ NA_integer_),
         formal     = case_when(unemp == 1 & informal == 0L ~ 1L,
                                unemp == 1 & informal == 1L ~ 0L, TRUE ~ NA_integer_),
         state_s     = case_when(formal   == 1L ~ 1L,
                                 informal == 1L ~ 2L,
                                 unempl   == 1L ~ 3L,
                                 TRUE ~ NA_integer_))
gc()



################################## Droping variables ###################################################################

pnadc_q_pd = pnadc_q_pd |>
  select(-c(soc_sec, 
            soc_sec_two,
            literate, 
            type_school,
            enrollment,
            hs_drop,
            type_hs,
            dropout_age,
            dropout_school,
            reasf_unemp,
            reasf_unemp_two,
            reas_unemp_two,
            reas_unemp,
            time_unemp,
            college,
            tenure,
            tenure_m,
            tenure_y,
            tenure_yy))
gc()

################################################################ Creating Dummy Married #####################################################

# setDT(pnadc_q_pd)   # converte por referência, sem copiar
# 
# composicoes = pnadc_q_pd[
#   , .(comp_sig  = paste(sort(charact_hh), collapse = "-"),
#       n_obs     = uniqueN(indid),
#       n_oficial = first(number_hh_2)),
#   by = .(houseid, state, date_q)
# ][, roster_completo := (n_obs == n_oficial)]
# 
# setDF(pnadc_q_pd)                    # volta a data.frame para o dplyr
# composicoes = as_tibble(composicoes)
# 
# # Diagnóstico rápido: quantos domicílios têm roster incompleto?
# composicoes |>
#   count(roster_completo) |>
#   mutate(share = n / sum(n)) |>
#   print()
# 
# # ── 2. Combinações distintas observadas nos dados ─────────────────────────────
# combos = composicoes |>
#   count(comp_sig, name = "n_hh") |>
#   arrange(desc(n_hh))
# 
# message("Distinct: ", nrow(combos))
# 
# 
# combos$head_married = NA_integer_
# combos$son_married  = NA_integer_
# 
# for (i in seq_len(nrow(combos))) {
# 
#   codes = as.integer(strsplit(combos$comp_sig[i], "-")[[1]])
# 
#   # Evidências POSITIVAS de casamento (suas classificações):
#   has_spouse    = any(codes %in% c(2, 3))
#   has_soncouple = any(codes == 4)
#   has_enteado   = any(codes == 6)
#   has_nora      = any(codes == 7)
#   n_filhos      = sum(codes %in% c(4, 5))
# 
#   # Chefe: casado se vê cônjuge, filho-do-casal ou enteado (sua regra)
#   combos$head_married[i] = as.integer(has_spouse | has_soncouple | has_enteado)
# 
#   # Filho (4/5): casado se há genro/nora e ele é o único filho
#   combos$son_married[i]  = as.integer(has_nora & n_filhos == 1)
# }
# 
# 
# pnadc_q_pd = pnadc_q_pd |>
#   left_join(composicoes |>
#               select(houseid, state, date_q, comp_sig, roster_completo),
#             by = c("houseid", "state", "date_q")) |>
#   left_join(combos |> select(comp_sig, head_married, son_married),
#             by = "comp_sig")
# gc()
# 
# 
# pnadc_q_pd = pnadc_q_pd |>
#   mutate(married = case_when(charact_hh %in% c(2, 3, 7)                  ~ 1L,
#                              charact_hh == 1        & head_married == 1L ~ 1L,
#                              charact_hh %in% c(4,5) & son_married  == 1L ~ 1L,
#                              roster_completo                             ~ 0L,
#                             TRUE                                         ~ NA_integer_)) |>
#   select(-comp_sig, -head_married, -son_married, roster_completo)
# rm(combos, composicoes)
# gc()



##################################### Filters ##########################################################################

## age and hours ##

pnadc_q_pd = pnadc_q_pd |>
  filter(age >= 25 & age < 65,
         hours_main_e >= 15 | is.na(hours_main_e))
gc()

## by year ##

pnadc_q_pd = pnadc_q_pd |>
  filter(year >= 2016 & year <= 2019)
gc()


## filter by interview

pnadc_q_pd = pnadc_q_pd |>
  filter(interview == 1 | interview == 5)
gc()

## filter by hh characteristic

pnadc_q_pd = pnadc_q_pd |>
  filter(charact_hh <= 14)
gc()

## filter by people in the labor force
pnadc_q_pd = pnadc_q_pd           |>
  filter(laborforce == 1)               
gc()

## filter by wage_e and earnings

pnadc_q_pd = pnadc_q_pd |>
  filter(wage_e > 0     | is.na(wage_e)) |> 
  filter(ear_ind_e > 0  | is.na(ear_ind_e))
gc()

## filter by formal and UI

pnadc_q_pd = pnadc_q_pd %>%
  filter(!(ui_main == 1 & state_s == 1) | is.na(ui_main) | is.na(state_s))
gc()


##################################### Selecting Key Variables ########################################

pnadc_q_pd = pnadc_q_pd |>
  select(indid,
         houseid,
         date_q, 
         state_s,
         weight_1y,
         weight_2y,
         weight_3y,
         weight_4y,
         lhs, 
         hs,
         coll,
         age, 
         year, 
         quarter,
         interview,
         formal, 
         informal,
         unempl,
         laborforce,
         schooling_years,
         ui_main,
         ui_value_main,
         wage_e,
         wage_h,
         wage_all_e,
         ear_ind_e,
         selfemp_tot,
         selfemp_inf_cnpj,
         selfemp_for_cnpj)
gc()

########################### Dropping variables that education fell and select the max education in the panel ##############################


pnadc_q_pd = pnadc_q_pd                                   |>
  mutate(educ   = case_when(lhs  == 1 ~ 1L,
                            hs   == 1 ~ 2L,
                            coll == 1 ~ 3L))                |>
  arrange(indid, date_q)                                  |>
  group_by(indid)                                         |>
  mutate(educ_fell = any(educ < lag(educ), na.rm = TRUE)) |>
  ungroup()                                               |>
  filter(!educ_fell)                                      |>
  select(-educ_fell)
gc()



pnadc_q_pd = pnadc_q_pd                                                                 |>
  arrange(indid, date_q)                                                                |>
  group_by(indid)                                                                       |>
  mutate(max_educ = case_when(any(coll[age >= 25 & age <= 64] == 1, na.rm = TRUE) ~ 3L,
                              any(hs  [age >= 25 & age <= 64] == 1, na.rm = TRUE) ~ 2L,
                              any(lhs [age >= 25 & age <= 64] == 1, na.rm = TRUE) ~ 1L),
         coll = if_else(is.na(max_educ), coll, as.integer(max_educ == 3)),
         hs   = if_else(is.na(max_educ), hs,   as.integer(max_educ == 2)),
         lhs  = if_else(is.na(max_educ), lhs,  as.integer(max_educ == 1)))               |>
  select(-max_educ)                                                                      |>
  ungroup()
gc()


#################################### Now, we are going to calculate the flow transitions ###########################


###############################################
# Constructing lags and labor market flows
###############################################

pnadc_q_pd = pnadc_q_pd %>%
  mutate(education = case_when(lhs  == 1 ~ "LHS",
                                hs  == 1 ~ "HS",
                              coll  == 1 ~ "COLL",TRUE ~ NA_character_)) %>%
  arrange(indid, year, quarter) %>%
  group_by(indid) %>%
  mutate(lag_s         = lag(state_s),
         lag_interview = lag(interview),
         lag_date      = lag(year * 4 + quarter),
         lag_educ      = lag(education),
         quarter_gap = (year * 4 + quarter) - lag_date) %>%
  ungroup() %>%
  filter(interview == 5,
     lag_interview == 1,
     quarter_gap == 4,
     lag_s %in% 1:3,
     state_s %in% 1:3)
gc()


###############################################
# Constructing destination indicators
###############################################

pnadc_flows = pnadc_q_pd %>%
  filter(!is.na(weight_4y),
                weight_4y > 0) %>%
  select(indid,
         date_q,
          lag_s,
       lag_educ,
        state_s,
       weight_4y) %>%
  mutate(share = 1L,
       state_s = factor(state_s, levels = 1:3)) %>%
  pivot_wider(id_cols = c(indid, date_q, lag_s, lag_educ, weight_4y),
    names_from = state_s,
    values_from = share,
    names_prefix = "dest_",
    names_expand = TRUE,
    values_fill = 0) %>%
  rename(formal   = dest_1,
         informal = dest_2,
         unemp    = dest_3 )
gc()


###############################################
# Overall labor market flows
###############################################

pnadc_q_pd_all = pnadc_flows %>%
  group_by(date_q, lag_s) %>%
  summarise(formal   = sum(formal*weight_4y),
            informal = sum(informal*weight_4y),
            unemp    = sum(unemp*weight_4y),
            .groups = "drop") %>%
  mutate(total = formal + informal + unemp,
    s_formal   = 100*formal/total,
    s_informal = 100*informal/total,
    s_unemp    = 100*unemp/total,
    lag_s = case_when(lag_s == 1 ~ "formal", lag_s == 2 ~ "informal", lag_s == 3 ~ "unemp"))
print(pnadc_q_pd_all)
gc()


###############################################
# Average labor market transition probabilities: by year and by month
###############################################

transition_average_yrl = pnadc_q_pd_all %>%
  group_by(lag_s) %>%
  summarise(formal = sum(formal,   na.rm = TRUE),
          informal = sum(informal, na.rm = TRUE),
             unemp = sum(unemp,    na.rm = TRUE),.groups = "drop") %>%
  mutate(total = formal + informal + unemp,
    s_formal   = 100*formal/total,
    s_informal = 100*informal/total,
    s_unemp    = 100*unemp/total) %>%
  select(lag_s, s_formal, s_informal, s_unemp)
gc()


###############################################
# Monthly transition probabilities
###############################################

transition_average_mth = transition_average_yrl %>%
  pivot_longer(cols = starts_with("s_"),names_to = "destination",values_to = "prob_yrl") %>%
  mutate(destination = recode(destination, s_formal = "formal", s_informal = "informal", s_unemp = "unemp"),
         transition = case_when(lag_s == "unemp"    & destination == "formal"   ~ "U-F",
                                lag_s == "unemp"    & destination == "informal" ~ "U-I",
                                lag_s == "formal"   & destination == "informal" ~ "F-I",
                                lag_s == "formal"   & destination == "unemp"    ~ "F-U",
                                lag_s == "informal" & destination == "formal"   ~ "I-F",
                                lag_s == "informal" & destination == "unemp"    ~ "I-U",TRUE ~ NA_character_)) %>%
  filter(!is.na(transition)) %>%
  mutate(prob_mth = 100*(1 - (1 - prob_yrl/100)^(1/12))) %>%
  select(transition, prob_yrl, prob_mth)
print(transition_average_mth)
gc()



###############################################
# Labor market transitions by origin quarter
###############################################

transition_q = pnadc_flows %>%
  group_by(date_q, lag_s) %>%
  summarise(formal   = sum(formal*weight_4y),
            informal = sum(informal*weight_4y),
            unemp    = sum(unemp*weight_4y),.groups = "drop") %>%
  mutate(total = formal + informal + unemp,
         p_formal   = 100*formal/total,
         p_informal = 100*informal/total,
         p_unemp    = 100*unemp/total) %>%
  pivot_longer(cols = starts_with("p_"), names_to = "destination", values_to = "probability") %>%
  mutate(transition = case_when(lag_s == 3 & destination == "p_formal"   ~ "U-F",
                                lag_s == 3 & destination == "p_informal" ~ "U-I",
                                lag_s == 1 & destination == "p_informal" ~ "F-I",
                                lag_s == 2 & destination == "p_formal"   ~ "I-F",
                                lag_s == 1 & destination == "p_unemp"    ~ "F-U",
                                lag_s == 2 & destination == "p_unemp"    ~ "I-U",TRUE ~ NA_character_)) %>%
  filter(!is.na(transition)) %>%
  mutate(date_origin = date_q - 1,
         time = as.numeric(date_origin),
         transition = factor(transition, levels = c("U-F", "U-I","F-I", "I-F","F-U", "I-U"))) %>%
  arrange(date_origin, transition)
print(transition_q)
gc()



#####################################################
# Table that show the average labor-market transition
#####################################################



###############################################
# Average labor market transitions: 2016-2019
###############################################

###############################################
# Average labor market transitions
###############################################

graph_transitions_avg = transition_average_mth %>%
  mutate(transition = factor(transition,levels = c("U-F",
                                                   "U-I",
                                                   "F-I",
                                                   "I-F",
                                                   "F-U",
                                                   "I-U"))) %>%
  ggplot(aes(x = transition, y = prob_yrl)) +
  geom_col(aes(fill = transition),width = 0.65) +
  scale_fill_manual(values = c("U-F" = "black", "U-I" = "red",
                               "F-I" = "black", "I-F" = "red",
                               "F-U" = "black", "I-U" = "red"), guide = "none") +
  geom_text(aes(label = sprintf("%.1f%%", prob_yrl)),vjust = -0.5,size = 4.5) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Average transitions (%)",
    subtitle = "Annual transitions",
    caption = "Source: PNADC - IBGE",
    x = NULL,
    y = "Annual transition probability (%)") +
  theme_classic(base_size = 20) +
  theme(plot.title = element_text(face = "bold"),
       axis.text.x = element_text(size = 16))
print(graph_transitions_avg)
ggsave("flow_average_all.pdf",plot = graph_transitions_avg, width = 9, height = 6,units = "in")

###############################################
# Graph 1: Job Finding and Sectoral Mobility
###############################################

graph_transitions = transition_q %>%
  filter(transition %in% c("U-F", "U-I")) %>%
  ggplot(aes(x = time, y = probability, color = transition, linetype = transition, group = transition)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  scale_color_manual(name = NULL, values = c(  "U-F" = "black", "U-I" = "red")) +
  scale_linetype_manual(name = NULL,values = c("U-F" = "solid", "U-I" = "dotted")) +
  scale_x_continuous(breaks = seq(2016, 2018.75, by = 0.25),
                     labels = function(x) {
                       quarter = round((x - floor(x)) * 4) + 1
                       paste0("Q", quarter, "\n",ifelse(quarter == 2, floor(x), ""))}) +
  labs(title = "Transition into employment (%)",
       subtitle = "Annual rates",
       caption  = "Source: PNADC - IBGE",
       x = NULL,
       y = "Transition probability (%)",
       color = NULL) +
  theme_classic(base_size = 20) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_text(size = 16, lineheight = 1.5),
        legend.position  = "top",
        strip.background = element_blank(),
        strip.text = element_text(face = "bold"))
print(graph_transitions)
ggsave("flow_emp_q.pdf",plot = graph_transitions, width = 9, height = 6, units = "in")


graph_transitions = transition_q %>%
  filter(transition %in% c("F-U", "I-U")) %>%
  ggplot(aes(x = time, y = probability, color = transition, linetype = transition, group = transition)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  scale_color_manual(name = NULL, values   = c("F-U" = "black", "I-U" = "red")) +
  scale_linetype_manual(name = NULL,values = c("F-U" = "solid", "I-U" = "dotted")) +
  scale_x_continuous(breaks = seq(2016, 2018.75, by = 0.25),
                     labels = function(x) {
                       quarter = round((x - floor(x)) * 4) + 1
                       paste0("Q", quarter, "\n",ifelse(quarter == 2, floor(x), ""))}) +
  labs(title = "Transition into unemployment (%)",
       subtitle = "Annual rates",
       caption  = "Source: PNADC - IBGE",
       x = NULL,
       y = "Transition probability (%)",
       color = NULL) +
  theme_classic(base_size = 20) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_text(size = 16,lineheight = 1.5),
        legend.position  = "top",
        strip.background = element_blank(),
        strip.text = element_text(face = "bold"))
print(graph_transitions)
ggsave("flow_une_q.pdf",plot = graph_transitions, width = 9, height = 6, units = "in")


graph_transitions = transition_q %>%
  filter(transition %in% c("F-I", "I-F")) %>%
  ggplot(aes(x = time, y = probability, color = transition, linetype = transition, group = transition)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.8) +
  scale_color_manual(name = NULL,   values = c("F-I" = "black", "I-F" = "red")) +
  scale_linetype_manual(name = NULL,values = c("F-I" = "solid", "I-F" = "dotted")) +
  scale_x_continuous(breaks = seq(2016, 2018.75, by = 0.25),
                     labels = function(x) {
                       quarter = round((x - floor(x)) * 4) + 1
                       paste0("Q", quarter, "\n",ifelse(quarter == 2, floor(x), ""))}) +
  labs(title = "Transition between sectors (%)",
       subtitle = "Annual rates",
       caption  = "Source: PNADC - IBGE",
       x = NULL,
       y = "Transition probability (%)",
       color = NULL) +
  theme_classic(base_size = 20) +
  theme(plot.title = element_text(face = "bold"),
        axis.text.x = element_text(size = 16,lineheight = 1.5),
        legend.position  = "top",
        strip.background = element_blank(),
        strip.text = element_text(face = "bold"))
print(graph_transitions)
ggsave("flow_fi_q.pdf",plot = graph_transitions, width = 9, height = 6, units = "in")




############################# Now, let's compute the flow by education ############################


###############################################
# Annual labor market transitions by education
###############################################

transition_educ_yrl = pnadc_flows %>%
  group_by(lag_educ, lag_s) %>%
  summarise(formal   = sum(formal, na.rm = TRUE),
            informal = sum(informal, na.rm = TRUE),
            unemp    = sum(unemp, na.rm = TRUE),.groups = "drop") %>%
  mutate(total = formal + informal + unemp,
    s_formal   = 100*formal/total,
    s_informal = 100*informal/total,
    s_unemp    = 100*unemp/total) %>%
  select(lag_educ, lag_s, s_formal, s_informal, s_unemp)
print(transition_educ_yrl, n = Inf)
gc()


###############################################
# Monthly labor market transitions by education
###############################################

###############################################
# Monthly labor market transitions by education
###############################################

transition_educ_mth = transition_educ_yrl %>%
  pivot_longer(cols = starts_with("s_"),names_to = "destination",values_to = "prob_yrl") %>%
  mutate(destination = recode(destination, s_formal   = "formal",
                                           s_informal = "informal",
                                           s_unemp    = "unemp"),
    transition = case_when(lag_s == 3 & destination == "formal"   ~ "U-F",
                           lag_s == 3 & destination == "informal" ~ "U-I",
                           lag_s == 1 & destination == "informal" ~ "F-I",
                           lag_s == 1 & destination == "unemp"    ~ "F-U",
                           lag_s == 2 & destination == "formal"   ~ "I-F",
                           lag_s == 2 & destination == "unemp"    ~ "I-U",TRUE ~ NA_character_)) %>%
  filter(!is.na(transition)) %>%
  mutate(prob_mth = 100*(1 - (1 - prob_yrl/100)^(1/12))) %>%
  select(lag_educ, transition, prob_yrl, prob_mth)
print(transition_educ_mth, n = Inf)
gc()



