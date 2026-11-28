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
  filter(wage_e > 0     | is.na(wage_e)) 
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
         ear_hh_e,
         ear_hh_e_2,
         ear_hh_e_pc,
         ear_hh_e_pc_2,
         ear_hh_all,
         ear_hh_be,
         ear_hh_oth,
         ear_hh_all_h_e,
         ear_hh_all_h_e_2,
         ear_hh_all_h_e_pc,
         ear_hh_all_h_e_pc_2,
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




###############################################
# Individual earnings quintiles
###############################################

###############################################
# Income definition
###############################################

income_def = "ear_hh_e"

# Alternative definitions:
# income_def = "wage_e"
# income_def = "wage_all_e"
# income_def = "wage_h"

###############################################
# Income quintiles
###############################################

pnadc_income = pnadc_q_pd %>%
  mutate(
    income = .data[[income_def]],
    income_q = ntile(income, 5)
  )

# Checking income quintiles

pnadc_income %>%
  filter(!is.na(income_q)) %>%
  group_by(income_q) %>%
  summarise(
    n = n(),
    min_income = min(income),
    median_income = median(income),
    max_income = max(income),
    .groups = "drop"
  ) %>%
  print(n = Inf)


###############################################
# Income quintiles
###############################################

pnadc_income = pnadc_q_pd %>%
  mutate(
    income = .data[[income_def]],
    income_q = ntile(income, 5)
  )

# Checking income quintiles

pnadc_income %>%
  filter(!is.na(income_q)) %>%
  group_by(income_q) %>%
  summarise(
    n = n(),
    min_income = min(income),
    median_income = median(income),
    max_income = max(income),
    .groups = "drop"
  ) %>%
  print(n = Inf)



###############################################
# Distribution of UI recipients by income quintile
###############################################

ui_quintile = pnadc_income %>%
  filter(
    interview == 1,
    ui_main == 1,
    !is.na(income_q),
    !is.na(weight_4y),
    weight_4y > 0
  ) %>%
  group_by(income_q) %>%
  summarise(
    ui_receivers = sum(weight_4y),
    .groups = "drop"
  ) %>%
  mutate(
    ui_share = 100 * ui_receivers / sum(ui_receivers)
  )

print(ui_quintile, n = Inf)



###############################################
# UI distribution graph
###############################################

graph_ui_income = ui_quintile %>%
  ggplot(aes(x = factor(income_q), y = ui_share)) +
  geom_col(fill = "black", width = 0.65) +
  geom_text(
    aes(label = sprintf("%.1f%%", ui_share)),
    vjust = -0.5,
    size = 4.5
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Distribution of UI Recipients by Income Quintile",
    subtitle = paste0("2016–2019 | Income: ", income_def),
    caption = "Source: PNADC - IBGE",
    x = "Income Quintile",
    y = "Share of UI recipients (%)"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold")
  )

print(graph_ui_income)

ggsave(
  paste0("ui_distribution_", income_def, ".pdf"),
  plot = graph_ui_income,
  width = 9,
  height = 6,
  units = "in"
)



###############################################
# Labor market transitions by income quintile
###############################################

pnadc_income_flows = pnadc_income %>%
  arrange(indid, year, quarter) %>%
  group_by(indid) %>%
  mutate(
    lag_s = lag(state_s),
    lag_interview = lag(interview),
    lag_date = lag(year * 4 + quarter),
    lag_income_q = lag(income_q),
    quarter_gap = (year * 4 + quarter) - lag_date
  ) %>%
  ungroup() %>%
  filter(
    interview == 5,
    lag_interview == 1,
    quarter_gap == 4,
    lag_s %in% c(1, 2),
    state_s %in% 1:3,
    !is.na(lag_income_q),
    !is.na(weight_4y),
    weight_4y > 0
  )


###############################################
# Annual transitions into unemployment
###############################################

transition_income_yrl = pnadc_income_flows %>%
  group_by(lag_income_q, lag_s) %>%
  summarise(
    total = sum(weight_4y),
    unemp = sum(weight_4y * (state_s == 3)),
    .groups = "drop"
  ) %>%
  mutate(
    probability = 100 * unemp / total,
    transition = case_when(
      lag_s == 1 ~ "F-U",
      lag_s == 2 ~ "I-U"
    )
  ) %>%
  select(
    income_q = lag_income_q,
    transition,
    probability
  )

print(transition_income_yrl, n = Inf)


###############################################
# Transitions into unemployment by income quintile
###############################################

graph_transition_income = transition_income_yrl %>%
  ggplot(
    aes(
      x = factor(income_q),
      y = probability,
      fill = transition
    )
  ) +
  geom_col(
    position = "dodge",
    width = 0.7
  ) +
  scale_fill_manual(
    values = c(
      "F-U" = "black",
      "I-U" = "red"
    )
  ) +
  labs(
    title = "Transitions into Unemployment by Income Quintile",
    subtitle = paste0("Annual transitions | Income: ", income_def),
    caption = "Source: PNADC - IBGE",
    x = "Income Quintile",
    y = "Annual transition probability (%)",
    fill = NULL
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "top"
  )

print(graph_transition_income)

ggsave(
  paste0("transitions_income_", income_def, ".pdf"),
  plot = graph_transition_income,
  width = 9,
  height = 6,
  units = "in"
)


###############################################
# Income availability among UI recipients
###############################################

income_diagnostic = pnadc_income %>%
  filter(
    interview == 1,
    !is.na(ui_main)
  ) %>%
  group_by(ui_main) %>%
  summarise(
    observations = n(),
    income_available = 100 * mean(!is.na(income)),
    median_income = median(income, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(income_definition = income_def)

print(income_diagnostic)