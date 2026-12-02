# Load libraries -----------------------------------------------------------

if (!requireNamespace("pacman", quietly = TRUE)) {
  install.packages("pacman", repos = "https://cloud.r-project.org")
}
pacman::p_load(REDCapR, dplyr, tidyr, stringr, lubridate, zoo)

# Load data -----------------------------------------------------------------
vigi_banasa_token <- Sys.getenv("vigi_banasa_token")
vigi_panta_token <- Sys.getenv("vigi_panta_token")

uri <- "https://redcap.ucdenver.edu/api/"

banasa <- 
  REDCapR::redcap_read(
    redcap_uri  = uri, 
    token = vigi_banasa_token
  )$data

panta <- 
  REDCapR::redcap_read(
    redcap_uri  = uri, 
    token = vigi_panta_token
  )$data

# Processing -----------------------------------------------------------------
# dates in the right format
banasa$f_muestra <- ymd(banasa$f_muestra)
banasa$fech_tom <- ymd(banasa$fech_tom)

panta$f_muestra <- ymd(panta$f_muestra)
panta$fech_tom <- ymd(panta$fech_tom)

# get rid of any blanks (non-filled out fichas)
banasa <- banasa %>%
  filter(!(is.na(f_muestra) & is.na(fech_tom)))

panta <- panta %>%
  filter(!(is.na(f_muestra) & is.na(fech_tom)))


#bind banasa and panta together with their respective farm label
# Find common columns
common_cols <- intersect(names(panta), names(banasa))


#this function ensures the common columns are the same class 
coerce_to_class <- function(x, template) {
  if (inherits(template, "hms") || inherits(template, "difftime")) {
    hms::parse_hm(substr(as.character(x), 1, 5))
  } else if (inherits(template, "Date")) {
    as.Date(x)
  } else if (inherits(template, "POSIXct")) {
    as.POSIXct(x)
  } else if (is.factor(template)) {
    factor(x, levels = levels(template))
  } else if (is.integer(template)) {
    as.integer(x)
  } else if (is.numeric(template)) {
    as.numeric(x)
  } else if (is.logical(template)) {
    as.logical(x)
  } else {
    as.character(x)
  }
}

# Align panta's column types to banasa's
panta <- panta %>%
  select(all_of(common_cols)) %>%
  mutate(across(all_of(common_cols),
                ~ coerce_to_class(., banasa[[cur_column()]]))) %>%
  mutate(lugar = "Pantaleon")

# Align banasa and add lugar label
banasa <- banasa %>%
  select(all_of(common_cols)) %>%
  mutate(lugar = "Banasa")

# Combine them
vigifinca <- bind_rows(panta, banasa)

# Resp results -----------------------------------------------------------------
# Set this to TRUE to exclude post-June 23 samples without flu or RSV testing
exclude_flu_rsv_in_range <- TRUE
cutoff_start <- as.Date("2025-06-23")
cutoff_end   <- as.Date("2025-07-16")

resp_results <- vigifinca %>%
  filter(
    !is.na(f_muestra)
  ) %>%
  mutate(
    epiweek = epiweek(f_muestra),
    year = year(f_muestra),
    fecha_muestra = f_muestra
  ) %>%
  group_by(record_id, epiweek, year,  fecha_muestra, lugar) %>%
  summarize(
    total_tested = n_distinct(record_id),
    total_pos = n_distinct(record_id[virus_detectado___1 == 0], na.rm = TRUE),
    total_neg = n_distinct(record_id[virus_detectado___1 == 1], na.rm = TRUE),
    sars_cov2_pos = sum(virus_detectado___4 == 1, na.rm = TRUE),
    sars_cov2_neg = sum(virus_detectado___4 == 0, na.rm = TRUE),
    inf_a_pos = sum(virus_detectado___2 == 1, na.rm = TRUE),
    inf_a_neg = sum(virus_detectado___2 == 0, na.rm = TRUE),
    inf_b_pos = sum(virus_detectado___3 == 1, na.rm = TRUE),
    inf_b_neg = sum(virus_detectado___3 == 0, na.rm = TRUE),
    vsr_pos = sum(virus_detectado___5 == 1, na.rm = TRUE),
    vsr_neg = sum(virus_detectado___5 == 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    source = "Resp",
    
    #Zero out flu and RSV results if within the cutoff range and enabled
    inf_a_pos = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, inf_a_pos),
    inf_a_neg = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, inf_a_neg),
    inf_b_pos = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, inf_b_pos),
    sars_cov2_pos = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, sars_cov2_pos),
    inf_b_neg = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, inf_b_neg),
    vsr_pos   = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, vsr_pos),
    vsr_neg   = ifelse(exclude_flu_rsv_in_range & fecha_muestra >= cutoff_start & fecha_muestra <= cutoff_end & lugar == "Banasa", 0, vsr_neg)
  )

### coinfection and percent pos -----------------------------------------------
resp_results <- resp_results %>% mutate(
  coinfection = ifelse( inf_a_pos >= 1 &
                          (inf_b_pos >= 1 | vsr_pos >= 1 | sars_cov2_pos >= 1), 1,
                        ifelse( inf_b_pos >= 1 &
                                  (inf_a_pos >= 1 | vsr_pos >= 1 | sars_cov2_pos >= 1), 1,
                                ifelse( vsr_pos >= 1 &
                                          (inf_a_pos >= 1 | inf_b_pos >= 1 | sars_cov2_pos >= 1), 1,
                                        ifelse( sars_cov2_pos >= 1 &
                                                  (inf_a_pos >= 1 | inf_b_pos >= 1 | vsr_pos >= 1), 1, 0)))))

resp_results$sars_cov2_pos_corr <- ifelse(resp_results$coinfection == 1, 0, resp_results$sars_cov2_pos)
resp_results$inf_a_pos_corr     <- ifelse(resp_results$coinfection == 1, 0, resp_results$inf_a_pos)
resp_results$inf_b_pos_corr     <- ifelse(resp_results$coinfection == 1, 0, resp_results$inf_b_pos)
resp_results$vsr_pos_corr       <- ifelse(resp_results$coinfection == 1, 0, resp_results$vsr_pos)

# Dengue data -----------------------------------------------------------------
dengue_results <- vigifinca %>%
  filter(
    !is.na(fech_tom) 
  ) %>%  # Only dengue, exclude anyone with f_muestra
  mutate(
    epiweek = epiweek(fech_tom),
    year = year(fech_tom),
    fecha_muestra = fech_tom
  ) %>%
  group_by(record_id, epiweek, year,  fecha_muestra, lugar) %>%
  summarize(
    total_tested = n_distinct(record_id),
    ns1_pos = sum(p_ns1 == 1, na.rm = TRUE),
    ns1_neg = sum(p_ns1 == 2, na.rm = TRUE),
    igm_pos = sum(p_igm == 1, na.rm = TRUE),
    igm_neg = sum(p_igm == 2, na.rm = TRUE),
    igg_pos = sum(p_igg == 1, na.rm = TRUE),
    igg_neg = sum(p_igg == 2, na.rm = TRUE),
    pcr_pos = sum(p_pcr == 1, na.rm = TRUE),
    deng_pos = sum(ns1_pos == 1 |igm_pos == 1  |pcr_pos == 1 , na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(source = "Deng")

# Combine both into one unified results table 
vigifinca_results <- bind_rows(resp_results, dengue_results) %>%
  arrange(year, epiweek)

# convert epiweek/year to date
vigifinca_results <- vigifinca_results %>%
  mutate(epiweek_date = floor_date(fecha_muestra, unit = "week", week_start = 7))


vigifinca_results$week_start <- floor_date(vigifinca_results$fecha_muestra, unit = "week", week_start = 7)  # changed to fecha_vigilancia
max_wk <- max(vigifinca_results$week_start, na.rm = TRUE)

vigifinca_results_week <- vigifinca_results %>% group_by(week_start, lugar, source) %>% 
  summarise(total_tested = sum(total_tested), inf_a_pos = sum(inf_a_pos), 
            inf_b_pos = sum(inf_b_pos), vsr_pos = sum(vsr_pos),
            ns1_pos = sum(ns1_pos), igm_pos = sum(igm_pos), igg_pos = sum(igg_pos), deng_pos = sum(deng_pos),
            scv2_pos = sum(sars_cov2_pos), sars_cov2_pos_co = sum(sars_cov2_pos_corr), inf_a_pos_co = sum(inf_a_pos_corr),
            inf_b_pos_co = sum(inf_b_pos_corr), vsr_pos_co = sum(vsr_pos_corr),
            conif= sum(coinfection)) %>% 
  ungroup() %>%
  # Fill weeks with no testing so rolling sums use true neighboring weeks
  group_by(lugar, source) %>%
  complete(week_start = seq(min(week_start), max_wk, by = "week")) %>%
  ungroup() %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))



#estimated farm size
vigifinca_results_week$month <- month(vigifinca_results_week$week_start)
vigifinca_results_week$denom <- ifelse(vigifinca_results_week$lugar == "Pantaleon" & (vigifinca_results_week$month <6 | vigifinca_results_week$month >10), 7000,
                                       ifelse(vigifinca_results_week$lugar == "Pantaleon" ,5000, ifelse(vigifinca_results_week$lugar == "Banasa" & (vigifinca_results_week$month <4 | vigifinca_results_week$month >9),
                                                                                                        2000, 3000  )))


# Rolling data by farm -----------------------------------------------------------------


# correct rolling so that partial rolling averages are calculated at tbe edges 
roll3 <- function(x) rollapply(x, width = 3, FUN = sum,
                               partial = TRUE, align = "center")

# When nobody was tested, rates are 0 instead of NaN (0/0)
zero_empty_rates <- function(df) {
  df %>%
    mutate(
      across(ends_with("_rate"),      ~ ifelse(total_tested == 0,      0, .x)),
      across(ends_with("_rate_roll"), ~ ifelse(total_tested_roll == 0, 0, .x)),
      across(contains("_inc"),        ~ ifelse(is.finite(.x), .x, 0))
    )
}

#rolling results by farm
vigifinca_results_roll <- vigifinca_results_week %>%
  arrange(lugar, source, week_start) %>%   # critical: rollsum has no date awareness
  group_by(lugar, source) %>%
  mutate(
    # rolling sums (3-week centered window)
    total_tested_roll = roll3(total_tested),
    inf_a_pos_roll    = roll3(inf_a_pos),
    inf_b_pos_roll    = roll3(inf_b_pos),
    vsr_pos_roll      = roll3(vsr_pos),
    ns1_pos_roll      = roll3(ns1_pos),
    igm_pos_roll      = roll3(igm_pos),
    igg_pos_roll      = roll3(igg_pos),
    deng_pos_roll     = roll3(deng_pos),
    scv2_pos_roll     = roll3(scv2_pos),
    denom_roll        = roll3(denom),
    
    # raw (weekly) test positivity
    inf_a_pos_rate = inf_a_pos / total_tested,
    inf_b_pos_rate = inf_b_pos / total_tested,
    vsr_pos_rate   = vsr_pos   / total_tested,
    ns1_pos_rate   = ns1_pos   / total_tested,
    igm_pos_rate   = igm_pos   / total_tested,
    igg_pos_rate   = igg_pos   / total_tested,
    deng_pos_rate   = deng_pos   / total_tested,
    scv2_pos_rate   = scv2_pos   / total_tested,
    
    
    # raw (weekly) incidence
    inf_a_pos_inc = inf_a_pos / denom,
    inf_b_pos_inc = inf_b_pos / denom,
    vsr_pos_inc   = vsr_pos   / denom,
    ns1_pos_inc   = ns1_pos   / denom,
    igm_pos_inc   = igm_pos   / denom,
    igg_pos_inc   = igg_pos   / denom,
    deng_pos_inc   = deng_pos / denom,
    scv2_pos_inc   = scv2_pos / denom,
    tested_inc  = total_tested / denom,
    
    # rolling test positivity (rolling positives / rolling tested)
    inf_a_pos_rate_roll = inf_a_pos_roll / total_tested_roll,
    inf_b_pos_rate_roll = inf_b_pos_roll / total_tested_roll,
    vsr_pos_rate_roll   = vsr_pos_roll   / total_tested_roll,
    ns1_pos_rate_roll   = ns1_pos_roll   / total_tested_roll,
    igm_pos_rate_roll   = igm_pos_roll   / total_tested_roll,
    igg_pos_rate_roll   = igg_pos_roll   / total_tested_roll,
    deng_pos_rate_roll   = deng_pos_roll / total_tested_roll,
    scv2_pos_rate_roll   = scv2_pos_roll  / total_tested_roll,
    
    inf_a_pos_inc_roll = inf_a_pos_roll / denom_roll,
    inf_b_pos_inc_roll = inf_b_pos_roll / denom_roll,
    vsr_pos_inc_roll   = vsr_pos_roll   / denom_roll,
    ns1_pos_inc_roll   = ns1_pos_roll   / denom_roll,
    igm_pos_inc_roll   = igm_pos_roll   / denom_roll,
    igg_pos_inc_roll   = igg_pos_roll   / denom_roll,
    scv2_pos_inc_roll   = scv2_pos_roll / denom_roll,
    deng_pos_inc_roll   = deng_pos_roll / denom_roll,
    tested_inc_roll   = total_tested_roll / denom_roll
    
  ) %>%
  ungroup() %>%
  zero_empty_rates()

# Rolling data overall -----------------------------------------------------------------

# make overall dataset 
vigifinca_results_week_overall <- vigifinca_results %>% group_by(week_start, source) %>% 
  summarise(total_tested = sum(total_tested), inf_a_pos = sum(inf_a_pos), 
            inf_b_pos = sum(inf_b_pos), vsr_pos = sum(vsr_pos),
            ns1_pos = sum(ns1_pos), igm_pos = sum(igm_pos),
            igg_pos = sum(igg_pos),deng_pos = sum(deng_pos), scv2_pos =sum(sars_cov2_pos),
            sars_cov2_pos_co = sum(sars_cov2_pos_corr), inf_a_pos_co = sum(inf_a_pos_corr),
            inf_b_pos_co = sum(inf_b_pos_corr), vsr_pos_co = sum(vsr_pos_corr),
            conif= sum(coinfection)) %>%   ungroup() %>%
             group_by(source) %>%
             complete(week_start = seq(min(week_start), max_wk, by = "week")) %>%
             ungroup() %>%
              mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

vigifinca_results_week_overall$month <- month(vigifinca_results_week_overall$week_start)
vigifinca_results_week_overall$denom <- ifelse(vigifinca_results_week_overall$month <4 | vigifinca_results_week_overall$month >10, 9000,
                                               ifelse(vigifinca_results_week_overall$month <6 ,10000, 
                                                      ifelse(vigifinca_results_week_overall$month %in% c(6,7,8,9), 8000,  7000)))

vigifinca_results_roll_overall <- vigifinca_results_week_overall %>%
  arrange( source, week_start) %>%   
  group_by( source) %>%
  mutate(
    # rolling sums (3-week centered window)
    total_tested_roll = roll3(total_tested),
    inf_a_pos_roll    = roll3(inf_a_pos),
    inf_b_pos_roll    = roll3(inf_b_pos),
    vsr_pos_roll      = roll3(vsr_pos),
    ns1_pos_roll      = roll3(ns1_pos),
    igm_pos_roll      = roll3(igm_pos),
    igg_pos_roll      = roll3(igg_pos),
    deng_pos_roll     = roll3(deng_pos),
    scv2_pos_roll     = roll3(scv2_pos),
    denom_roll        = roll3(denom),
    
    # raw (weekly) test positivity
    inf_a_pos_rate = inf_a_pos / total_tested,
    inf_b_pos_rate = inf_b_pos / total_tested,
    vsr_pos_rate   = vsr_pos   / total_tested,
    ns1_pos_rate   = ns1_pos   / total_tested,
    igm_pos_rate   = igm_pos   / total_tested,
    igg_pos_rate   = igg_pos   / total_tested,
    deng_pos_rate   = deng_pos / total_tested,
    scv2_pos_rate   = scv2_pos  / total_tested,
    
    
    # raw (weekly) incidence
    inf_a_pos_inc = inf_a_pos / denom,
    inf_b_pos_inc = inf_b_pos / denom,
    vsr_pos_inc   = vsr_pos   / denom,
    ns1_pos_inc   = ns1_pos   / denom,
    igm_pos_inc   = igm_pos   / denom,
    igg_pos_inc   = igg_pos   / denom,
    deng_pos_inc   = deng_pos   / denom,
    scv2_pos_inc   = scv2_pos   / denom,
    tested_inc  = total_tested / denom,
    
    # rolling test positivity (rolling positives / rolling tested)
    inf_a_pos_rate_roll = inf_a_pos_roll / total_tested_roll,
    inf_b_pos_rate_roll = inf_b_pos_roll / total_tested_roll,
    vsr_pos_rate_roll   = vsr_pos_roll   / total_tested_roll,
    ns1_pos_rate_roll   = ns1_pos_roll   / total_tested_roll,
    igm_pos_rate_roll   = igm_pos_roll   / total_tested_roll,
    igg_pos_rate_roll   = igg_pos_roll   / total_tested_roll,
    deng_pos_rate_roll   = deng_pos_roll   / total_tested_roll,
    scv2_pos_rate_roll   = scv2_pos_roll   / total_tested_roll,
    
    inf_a_pos_inc_roll = inf_a_pos_roll / denom_roll,
    inf_b_pos_inc_roll = inf_b_pos_roll / denom_roll,
    vsr_pos_inc_roll   = vsr_pos_roll   / denom_roll,
    ns1_pos_inc_roll   = ns1_pos_roll   / denom_roll,
    igm_pos_inc_roll   = igm_pos_roll   / denom_roll,
    igg_pos_inc_roll   = igg_pos_roll   / denom_roll,
    scv2_pos_inc_roll   = scv2_pos_roll   / denom_roll,
    deng_pos_inc_roll   = deng_pos_roll   / denom_roll,
    tested_inc_roll   = total_tested_roll   / denom_roll
    
  ) %>%
  ungroup() %>%
  zero_empty_rates()

vigifinca_results_roll_overall$lugar <- "Overall"

vigifinca_results_roll <- rbind(vigifinca_results_roll, vigifinca_results_roll_overall)

# Monthly data by date tested -----------------------------------------------------------------

finca_dates <- vigifinca_results %>%
  group_by(source) %>%
  summarise(
    first_month = floor_date(min(fecha_muestra, na.rm = TRUE), "month"),
    last_month  = floor_date(max(fecha_muestra, na.rm = TRUE), "month"),
    .groups = "drop"
  )

vigifinca_results_m <- bind_rows(
  vigifinca_results,
  vigifinca_results %>% mutate(lugar = "Overall")
) %>%
  mutate(month_start = floor_date(fecha_muestra, "month")) %>%
  group_by(month_start, lugar, source) %>%
  summarise(
    total_tested = sum(total_tested,  na.rm = TRUE),
    inf_a_pos    = sum(inf_a_pos,     na.rm = TRUE),
    inf_b_pos    = sum(inf_b_pos,     na.rm = TRUE),
    vsr_pos      = sum(vsr_pos,       na.rm = TRUE),
    scv2_pos     = sum(sars_cov2_pos, na.rm = TRUE),
    ns1_pos      = sum(ns1_pos,       na.rm = TRUE),
    igm_pos      = sum(igm_pos,       na.rm = TRUE),
    igg_pos      = sum(igg_pos,       na.rm = TRUE),
    pcr_pos      = sum(pcr_pos,       na.rm = TRUE),
    deng_pos     = sum(deng_pos,      na.rm = TRUE),
    .groups = "drop"
  ) %>%
  complete(
    month_start, lugar, source,
    fill = list(total_tested = 0, inf_a_pos = 0, inf_b_pos = 0, vsr_pos = 0, scv2_pos = 0,
                ns1_pos = 0, igm_pos = 0, igg_pos = 0, pcr_pos = 0, deng_pos = 0)
  ) %>%
  left_join(finca_dates, by = "source") %>%
  filter(month_start >= first_month, month_start <= last_month) %>%
  mutate(
    m = month(month_start),
    denom = case_when(
      lugar == "Pantaleon" & (m < 6 | m > 10) ~ 7000,
      lugar == "Pantaleon"                    ~ 5000,
      lugar == "Banasa" & (m < 4 | m > 9)     ~ 2000,
      lugar == "Banasa"                       ~ 3000,
      lugar == "Overall" & (m < 4 | m > 10)   ~ 9000,
      lugar == "Overall" & m < 6              ~ 10000,
      lugar == "Overall" & m %in% 6:9         ~ 8000,
      lugar == "Overall"                      ~ 7000
    ),
    person_months       = denom,
    inf_a_pos_inc_month = inf_a_pos    / person_months,
    inf_b_pos_inc_month = inf_b_pos    / person_months,
    vsr_pos_inc_month   = vsr_pos      / person_months,
    scv2_pos_inc_month  = scv2_pos     / person_months,
    ns1_pos_inc_month   = ns1_pos      / person_months,
    igm_pos_inc_month   = igm_pos      / person_months,
    igg_pos_inc_month   = igg_pos      / person_months,
    deng_pos_inc_month  = deng_pos     / person_months,
    tested_inc_month    = total_tested / person_months,
    period              = "month"
  ) %>%
  select(-m, -first_month, -last_month)

vigifinca_results_roll <- bind_rows(
  vigifinca_results_roll %>% mutate(period = "week"),
  vigifinca_results_m
)

write.csv(vigifinca_results_roll, file = "docs/vigifinca_incidence.csv", row.names = FALSE)

# Symptoms cleaning  -----------------------------------------------------------------

### correct Artritis (Edema de Articulaciones/Articulaciones Hinchadas)
vigifinca$sign_sintom___3 <- ifelse(vigifinca$sign_sintom___3 == 1 |
                                      vigifinca$sign_sintom___10 == 1, 1,vigifinca$sign_sintom___3  )


##clean up symptoms
vigifinca <- vigifinca %>% 
  rename( anorexia_d = sign_sintom___1,
          dolor_articular_d = sign_sintom___2,
          articulares_hinchados_d = sign_sintom___3,
          fatiga_d = sign_sintom___4,
          dolor_cabeza_d = sign_sintom___5,
          conjuntivitis_d = sign_sintom___6,
          diarrea_d = sign_sintom___7,
          dolor_abdominal_d = sign_sintom___8,
          dolor_ojos_d = sign_sintom___9,
          enterorragia_d = sign_sintom___11,
          epistaxis_d = sign_sintom___12,
          sarpullido_d = sign_sintom___13, 
          fiebre_d = sign_sintom___14, 
          hemorragia_encías_d = sign_sintom___15, 
          hemorragia_urinaria_d = sign_sintom___16, 
          hemorragia_vaginal_d = sign_sintom___17, 
          melena_d = sign_sintom___18, 
          dolor_cuerpo_d = sign_sintom___19, 
          petequias_d = sign_sintom___20, 
          piel_fria_d = sign_sintom___21, 
          sudoracion_d = sign_sintom___22, 
          tos_d = sign_sintom___23, 
          vomito_d = sign_sintom___24, 
          vomito_sangre_d = sign_sintom___25, 
          manifestaciones_neurologicas_d = sign_sintom___26)

#define ILI 
vigifinca$ili <-ifelse(vigifinca$fiebre_38 == 1 & (vigifinca$tos_p == 1 |vigifinca$odinofagia == 1),1,0 )

symptom_vars_r <- c(
  "fiebre_38", "ante_fiebre", "tos_p", "malestar", "dolor_decabeza",
  "dolor_muscular_articulaciones", "odinofagia", "rinorrea", "conjuntivitis",
  "adenopatia", "disnea", "p_gusto", "perdida_olfato", "nausea_vomitos",
  "diarrea_r", "alt_conciencia", "estridor", "tiraje", "aleteo_nasal",
  "vomitos_diarrea", "ili")

symptom_vars_d <- c(
  "anorexia_d", "dolor_articular_d", "articulares_hinchados_d",
  "fatiga_d" ,"dolor_cabeza_d","conjuntivitis_d","diarrea_d",
  "dolor_abdominal_d", "enterorragia_d",
  "epistaxis_d", "sarpullido_d",  "fiebre_d" , "hemorragia_encías_d" , 
  "hemorragia_urinaria_d",  "hemorragia_vaginal_d",  "melena_d", 
  "dolor_cuerpo_d", "petequias_d", "piel_fria_d", "sudoracion_d", 
  "tos_d" ,  "vomito_d" , "vomito_sangre_d" , "manifestaciones_neurologicas_d" )


# Respiratory symptom processing -----------------------------------------------------------------

symptom_results_resp <- vigifinca %>%
  filter(!is.na(f_visita_f)) %>%
  mutate(week_start = floor_date(f_visita_f, unit = "week", week_start = 7)) %>%
  group_by(record_id, lugar, week_start) %>%
  summarise(
    across(all_of(symptom_vars_r), ~ as.integer(any(.x == 1, na.rm = TRUE))),
    .groups = "drop"
  )


symptom_resp_weekly <- symptom_results_resp %>%
  group_by(week_start, lugar) %>%
  summarise(
    across(all_of(symptom_vars_r), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  complete(lugar, week_start = seq(min(week_start), max(week_start), by = "week"),
           fill = as.list(setNames(rep(0, length(symptom_vars_r)), symptom_vars_r)))
# Dengue symptom processing -----------------------------------------------------------------

symptom_results_deng <- vigifinca %>%
  filter(!is.na(fecha_visita)) %>%
  mutate(week_start = floor_date(fecha_visita, unit = "week", week_start = 7)) %>%
  group_by(record_id,lugar, week_start) %>%
  summarise(
    across(all_of(symptom_vars_d), ~ as.integer(any(.x == 1, na.rm = TRUE))),
    .groups = "drop"
  )

symptom_deng_weekly <- symptom_results_deng %>%
  group_by(week_start, lugar) %>%
  summarise(
    across(all_of(symptom_vars_d), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  complete(week_start, fill = as.list(setNames(rep(0, length(symptom_vars_d)), symptom_vars_d)))


# denominators from incidence  processing -----------------------------------------------------------------

counts <- vigifinca_results_roll %>% 
  filter(period == "week") %>%
  dplyr::select(week_start, lugar, source, denom, total_tested, denom_roll, total_tested_roll) 


# weekly symptom incidence by lugar  -----------------------------------------------------------------

symptom_resp_weekly$source <- "Resp"

symptom_incidence_resp <- symptom_resp_weekly %>%
  left_join(counts, by = c("week_start", "lugar", "source")) %>%
  mutate(across(all_of(symptom_vars_r), ~ replace_na(.x, 0))) %>%
  arrange(lugar, week_start) %>%
  group_by(lugar) %>%
  mutate(
    across(all_of(symptom_vars_r), ~ 1000 * .x / denom, .names = "{.col}_inc"),
    across(all_of(symptom_vars_r), ~ roll3(.x), .names = "{.col}_roll"),
    across(all_of(paste0(symptom_vars_r, "_roll")),
           ~ 1000 * .x / denom_roll,
           .names = "{sub('_roll$', '', .col)}_inc_roll")
  ) %>%
  ungroup()

symptom_deng_weekly$source <- "Deng"

symptom_incidence_deng <- symptom_deng_weekly %>%
  left_join(counts, by = c("week_start", "lugar", "source")) %>%
  mutate(across(all_of(symptom_vars_d), ~ replace_na(.x, 0))) %>%
  arrange(lugar, week_start) %>%
  group_by(lugar) %>%
  mutate(
    across(all_of(symptom_vars_d), ~ 1000 * .x / denom, .names = "{.col}_inc"),
    across(all_of(symptom_vars_d), ~ roll3(.x), .names = "{.col}_roll"),
    across(all_of(paste0(symptom_vars_d, "_roll")),
           ~ 1000 * .x / denom_roll,
           .names = "{sub('_roll$', '', .col)}_inc_roll")
  ) %>%
  ungroup()


# weekly symptom incidence overall  -----------------------------------------------------------------

symptom_resp_weekly_o <- symptom_results_resp %>%
  group_by(week_start) %>%
  summarise(
    across(all_of(symptom_vars_r), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  complete(week_start = seq(min(week_start), max(week_start), by = "week"),
           fill = as.list(setNames(rep(0, length(symptom_vars_r)), symptom_vars_r)))


symptom_resp_weekly_o$source <- "Resp"
symptom_resp_weekly_o$lugar <-  "Overall"

symptom_deng_weekly_o <- symptom_results_deng %>%
  group_by(week_start) %>%
  summarise(
    across(all_of(symptom_vars_d), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  complete(week_start, fill = as.list(setNames(rep(0, length(symptom_vars_d)), symptom_vars_d)))
symptom_deng_weekly_o$source <- "Deng"
symptom_deng_weekly_o$lugar <-  "Overall"

symptom_incidence_resp_o <- symptom_resp_weekly_o %>%
  left_join(counts, by = c("week_start", "lugar", "source")) %>%
  mutate(across(all_of(symptom_vars_r), ~ replace_na(.x, 0))) %>%
  arrange(lugar, week_start) %>%
  mutate(
    across(all_of(symptom_vars_r), ~ 1000 * .x / denom, .names = "{.col}_inc"),
    across(all_of(symptom_vars_r), ~ roll3(.x), .names = "{.col}_roll"),
    across(all_of(paste0(symptom_vars_r, "_roll")),
           ~ 1000 * .x / denom_roll,
           .names = "{sub('_roll$', '', .col)}_inc_roll")
  ) %>%
  ungroup()

symptom_incidence_deng_o <- symptom_deng_weekly_o %>%
  left_join(counts, by = c("week_start", "lugar", "source")) %>%
  mutate(across(all_of(symptom_vars_d), ~ replace_na(.x, 0))) %>%
  arrange(lugar, week_start) %>%
  group_by(lugar) %>%
  mutate(
    across(all_of(symptom_vars_d), ~ 1000 * .x / denom, .names = "{.col}_inc"),
    across(all_of(symptom_vars_d), ~ roll3(.x), .names = "{.col}_roll"),
    across(all_of(paste0(symptom_vars_d, "_roll")),
           ~ 1000 * .x / denom_roll,
           .names = "{sub('_roll$', '', .col)}_inc_roll")
  ) %>%
  ungroup()


# combine datasets by lugar  -----------------------------------------------------------------

symptom_incidence_resp_combined <- bind_rows(
  symptom_incidence_resp,
  symptom_incidence_resp_o 
)

symptom_incidence_deng_combined <- bind_rows(
  symptom_incidence_deng,
  symptom_incidence_deng_o 
)

# Monthly dengue symptoms by visit date -----------------------------------------------------------------

symptom_results_deng_m <- vigifinca %>%
  filter(!is.na(fecha_visita)) %>%
  mutate(month_start = floor_date(fecha_visita, "month")) %>%
  group_by(record_id, lugar, month_start) %>%
  summarise(
    across(all_of(symptom_vars_d), ~ as.integer(any(.x == 1, na.rm = TRUE))),
    .groups = "drop"
  )

symptom_deng_monthly <- bind_rows(
  symptom_results_deng_m,
  symptom_results_deng_m %>% mutate(lugar = "Overall")
) %>%
  group_by(month_start, lugar) %>%
  summarise(
    across(all_of(symptom_vars_d), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  complete(month_start, lugar,
           fill = as.list(setNames(rep(0, length(symptom_vars_d)), symptom_vars_d))) %>%
  left_join(
    vigifinca_results_m %>%
      filter(source == "Deng") %>%
      dplyr::select(month_start, lugar, person_months, total_tested),
    by = c("month_start", "lugar")
  ) %>%
  mutate(
    across(all_of(symptom_vars_d), ~ 1000 * .x / person_months, .names = "{.col}_inc_month"),
    source = "Deng",
    period = "month"
  )

symptom_incidence_deng_combined <- bind_rows(
  symptom_incidence_deng_combined %>% mutate(period = "week"),
  symptom_deng_monthly
)

write.csv(symptom_incidence_resp_combined, "docs/finca_symptom_incidence_resp.csv", row.names = FALSE)
write.csv(symptom_incidence_deng_combined, "docs/finca_symptom_incidence_deng.csv", row.names = FALSE)

