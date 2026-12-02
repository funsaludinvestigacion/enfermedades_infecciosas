#comentario
#library(shiny) #keep commented for app to be deployed on R Shiny

if (!requireNamespace("pacman", quietly = TRUE)) {
  install.packages("pacman", repos = "https://cloud.r-project.org")
}
pacman::p_load(dplyr, tidyr, ggplot2, lubridate, DT, plotly, 
               reactable, leaflet, shinythemes, patchwork, scales, htmltools, tibble )


# Load dataframes -----------------------------------------------------------------------
namru_biofire_summary <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/namru_biofire_summary_updated.csv")
gihsn_inc <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/gihsn_incidence_week.csv")
vigicasa_inc <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigicasa_resp_weekly.csv") 
vigicasa_inc_co <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigicasa_resp_weekly_coinf.csv")
resp_incidence_municipio <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigicasa_resp_incidence_muni.csv")
resp_incidence_age <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigicasa_resp_incidence_age.csv")
resp_incidence_sex <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigicasa_resp_incidence_sex.csv")
symptom_incidence <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigicasa_symptom_incidence.csv")
symptom_pathogen_stacked <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/symptom_pathogen_stacked.csv")
vigifinca_results_roll <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/vigifinca_incidence.csv")
vigifinca_symptoms_deng <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/finca_symptom_incidence_deng.csv")
vigifinca_symptoms_resp <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/finca_symptom_incidence_resp.csv")
demo_lab_info <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/todas_las_fichas.csv")
conteo_criterio <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/conteo_por_criterio.csv")
conteo_individuo <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/conteo_por_individuo.csv")
conteo_comunidad <- read.csv("https://raw.githubusercontent.com/funsaludinvestigacion/enfermedades_infecciosas/main/docs/conteo_por_comunidad.csv")
# load map objects
vigifinca_joined <- readRDS("vigifinca_joined.rds")
guate_json <- readRDS("guate_json.rds")

# Information about each study ------------------------
##BIOFIRE
Header_Biofire <- "Estudio Biofire: Pruebas de Enfermedades Infecciosas y Febriles"
Header_Biofire_eng <- "Biofire Study: Respiratory and Febrile Illness Tests"
Info_Biofire <- "En el Hospital Nacional de Coatepeque, a los pacientes que experimentan tos se les corre un panel respiratorio de Biofire. A los pacientes que experimentan fiebre 
(sin tos) se les corre una prueba para identificar  antígeno NS1 de Dengue. Dependiendo en la disponabilidad de pruebas, a los sujetos que salen con una prueba negativa para Dengue 
en la prueba de tamizaje, se les corre el panel febril de Biofire. Los paneles  de Biofire son pruebas de PCR para un amplio abanico de posibles resultados de enfermedades infecciosas. 
Los resultados acumulados de las pruebas de Biofire y Dengue NS1 están compartidos aquí, organizados por semana epidemiológica."
Info_Biofire_eng <- "At the National Hospital of Coatepeque, patients who experience cough are tested with a Biofire respiratory panel. Patients who experience fever (without cough) are tested for 
the Dengue NS1 antigen. Depending on the availability of tests, subjects who test negative for Dengue in the screening test have their sample tested on the Biofire febrile panel. Biofire panels are 
PCR tests for a wide range of possible infectious disease outcomes. The cumulative results of the Biofire and Dengue NS1 tests are shared here, organized by epidemiological week."

##GIHSN 
Header_GIHSN <- "Red Mundial de Vigilancia de Influenza en Hospitales"
Header_GIHSN_eng <- "Global Influenza Hospital Surveillance Network"
Info_GIHSN <- "Somos un sitio que forma parte de la Red Mundial de Vigilancia de Influenza (<a href='https://gihsn.org' target='_blank'>GIHSN</a>). En el Hospital Nacional 
de Coatepeque y el Hospital de Chimaltenango. Forman parte de esta vigilancia los pacientes que experimenten síntomas de fiebre y/o tos, a ellos se les corren pruebas de 
Sars-CoV-2, Influenza A/B y VSR y se secuencia los resultados positivos. Todos los datos son compartidos con la red mundial para mejorar capacidad de vigilancia, la decisiones 
vacunales de Influenza anual y respuesta a viruses respiratorios."
Info_GIHSN_eng <- "We are a site that is part of the Global Influenza Surveillance Network (<a href='https://gihsn.org' target='_blank'>GIHSN</a>). At the National Hospital of Coatepeque and the Hospital of Chimaltenango, 
patients who experience symptoms of fever and/or cough are part of this surveillance. They are tested for Sars-CoV-2, Influenza A/B, and RSV, and the positive results are sequenced. All data is shared with the global network to 
improve surveillance capacity, annual influenza vaccination decisions, and response to respiratory viruses."

gihsn_note <- "**Participantes analizados:** Todos los pacientes que cumplieron la definición de caso de infección respiratoria aguda (ARI; ver definiciones al final de la página).

**Denominadores estimados:** Los cálculos de incidencia usan denominadores basados en la capacidad hospitalaria aproximada (Hospital de Chimaltenango = 232 camas, Hospital de Coatepeque = 152 camas).

**Supresión de datos:** Para proteger la confidencialidad, no se muestran los valores de las semanas con menos de 5 personas analizadas. Los promedios móviles que incluyen una semana suprimida se siguen graficando, pero sus valores exactos se suprimen."

gihsn_note_eng <- "**Tested participants:** All patients who met the acute respiratory infection (ARI) case definition (see definitions at the bottom of the page).

**Estimated denominators:** Incidence calculations use denominators based on approximate hospital capacity (Hospital de Chimaltenango = 232 beds, Hospital de Coatepeque = 152 beds).

**Data suppression:** To protect confidentiality, values for weeks with fewer than 5 people tested are not displayed. Rolling averages that include a suppressed week are still plotted, but their exact values are suppressed."

gihsn_definitions <- "
#### Definiciones

Todos los pacientes que cumplen la definición de ARI tienen una muestra enviada para análisis y se incluyen en el conteo de 'total analizados'. El denominador de incidencia es la capacidad hospitalaria estimada del hospital u hospitales especificados en las notas correspondientes.

**Infección respiratoria aguda (ARI):** La definición de caso inicial incluye ≥1 de los siguientes síntomas durante uno o más días de evolución:

- Fiebre
- Tos
- Dolor de oídos
- Congestión nasal
- Rinorrea
- Dolor de garganta
- Vómitos después de toser
- Sibilancias
- Respiración laboriosa, rápida o superficial"


gihsn_definitions_eng <- "
#### Definitions
All patients who meet the definition of ARI have a sample sent for testing and will be included in the 'total tested' count. The incidence denominator is the estimated hospital capacity of the hospital(s) specified in relevent footnotes.
**Acute respiratory infection (ARI):** The initial case definition includes ≥1 of the following symptoms during one or more days of evolution:

- Fever
- Cough
- Earache
- Nasal congestion
- Rhinorrhea
- Sore throat
- Vomiting after coughing
- Wheezing
- Labored, rapid, or shallow breathing"


##VIGICASA
Header_VCasa     <- "VigiCasa: Vigilancia de enfermedades respiratorias y dengue en casas del Trifinio"
Header_VCasa_eng <- "VigiCasa: Respiratory and Dengue Illness Surveillance in Trifinio Houses"

casa_note <- "**Participantes vigilados:** Número de personas contactadas para la vigilancia de síntomas cada semana. Antes del 11 de enero de 2026 (inicio del formulario de vigilancia) se usa un estimado de 250.

**Participantes muestreados:** Número de personas que cumplieron los criterios de ARI o ALI (ver definiciones al final de la página).

**Supresión de datos:** Para proteger la confidencialidad, no se muestran los valores de las semanas (respiratorio) o meses (dengue y ALI) con menos de 5 personas muestreadas. Los promedios móviles que incluyen una semana suprimida se siguen graficando, pero sus valores exactos se suprimen. En los gráficos por municipio, sexo o grupo de edad, si algún grupo tiene menos de 5 personas muestreadas, se suprimen todos los grupos en ese período."

casa_note_eng <- "**Surveilled participants:** Number of people contacted for symptom surveillance each week. Before January 11, 2026 (when the surveillance form began), an estimate of 250 is used.

**Tested participants:** Number of people who met ARI or ALI criteria (see definitions at the bottom of the page).

**Data suppression:** To protect confidentiality, values for weeks (respiratory) or months (dengue and ALI) with fewer than 5 people tested are not displayed. Rolling averages that include a suppressed week are still plotted, but their exact values are suppressed. In the municipality, sex, and age group graphs, if any group has fewer than 5 people tested, all groups are suppressed for that period."


Info_VCasa <- "Estamos realizando vigilancia activa en hogares de las comunidades del Trifinio para detectar enfermedades respiratorias y enfermedades como dengue. Los miembros del hogar son evaluados dos veces por semana en busca de síntomas, y si se cumple una o ambas definiciones de caso, se toma una muestra nasal y/o una muestra de sangre, y se realizan pruebas de laboratorio."
Info_VCasa_defs <- "
#### Definiciones
**Infección respiratoria aguda (ARI):** La definición de caso inicial incluye ≥1 de los siguientes síntomas durante uno o más días de evolución:
- Fiebre
- Tos
- Dolor de oídos
- Congestión nasal
- Rinorrea
- Dolor de garganta
- Vómitos después de toser
- Sibilancias
- Respiración laboriosa, rápida o superficial

**Enfermedad similar a arbovirus (ALI):** 1 o más de los siguientes síntomas durante uno o más días de evolución (no explicados por otra etiología):

- Fiebre
- Erupción
- Dolor articular
- Conjuntivitis
- Dolor retroorbitario/ocular
- Dolor de cabeza
- Dolor muscular
- Articulaciones hinchadas"
Info_VCasa_eng <- "We are conducting active surveillance in houses in the Trifinio communities for respiratory illnesses and dengue-like illnesses. Household members are screened twice a week for symptoms, and if either or both case definitions are met, a nasal swab and/or blood sample is taken and lab tests are run."

Info_VCasa_defs_eng <- "
#### Definitions
**Acute respiratory infection (ARI):** The initial case definition includes ≥1 of the following symptoms during one or more days of evolution:

- Fever
- Cough
- Earache
- Nasal congestion
- Rhinorrhea
- Sore throat
- Vomiting after coughing
- Wheezing
- Labored, rapid, or shallow breathing

**Arbovirus-like illness (ALI):** 1 or more of the following symptoms during one or more days of evolution (not explained by another etiology):

- Fever
- Rash
- Joint pain
- Conjunctivitis
- Retro-orbital/eye pain
- Headache
- Muscle pain
- Swollen joints
"

####VIGIFINCA
Header_VFinca <- "Vigilancia de enfermedades respiratorias y dengue en fincas del sur centro de Guatemala."
Header_VFinca_eng <- "Respiratory and Dengue Illness Surveillance in South-Central Guatemalan Farms"
Info_VFinca <- "Estamos realizando vigilancia activa en trabajadores de fincas bananeras en la región del Trifinio y trabajadores de caña de azúcar en el centro de Guatemala. A los trabajadores que reportan síntomas que cumplen la(s) definición(es) de caso se les realizan pruebas de Influenza A/B, SARS-CoV-2 y VSR por hisopado nasal y/o de dengue por muestra de sangre."

finca_note <- "**Participantes analizados:** Número de trabajadores que cumplieron los criterios de ARI o ALI cada semana (respiratorio) o cada mes (dengue).

**Denominadores estimados:** Se basan en el tamaño estimado de la fuerza laboral estacional de las fincas.

**Supresión de datos:** Para proteger la confidencialidad, no se muestran los valores de las semanas (respiratorio) o meses (dengue) con menos de 5 personas muestreadas. Los promedios móviles que incluyen una semana suprimida se siguen graficando, pero sus valores exactos se suprimen. Si una finca tiene menos de 5 personas muestreadas, se suprimen ambas fincas en ese período; el total de ambos sitios solo se suprime si su propio conteo es menor de 5."

finca_note_eng <- "**Tested participants:** Number of workers who met ARI or ALI criteria each week (respiratory) or month (dengue).

**Estimated denominators:** Based on estimated seasonal farm workforce sizes.

**Data suppression:** To protect confidentiality, values for weeks (respiratory) or months (dengue) with fewer than 5 people tested are not displayed. Rolling averages that include a suppressed week are still plotted, but their exact values are suppressed. If either farm has fewer than 5 people tested, both farms are suppressed for that period; the combined total is suppressed only when its own count is below 5."

Info_VFinca_defs <- "
#### Definiciones
**Infección respiratoria aguda (ARI):** La definición de caso inicial incluye ≥1 de los siguientes síntomas durante uno o más días de evolución:

- Fiebre
- Tos
- Dolor de oídos
- Congestión nasal
- Rinorrea
- Dolor de garganta
- Vómitos después de toser
- Sibilancias
- Respiración laboriosa, rápida o superficial

**Enfermedad similar a arbovirus (ALI):** 1 o más de los siguientes síntomas durante uno o más días de evolución (no explicados por otra etiología):

- Fiebre
- Erupción
- Dolor articular
- Conjuntivitis
- Dolor retroorbitario/ocular
- Dolor de cabeza
- Dolor muscular
- Articulaciones hinchadas
"
Info_VFinca_eng <- "We are conducting active surveillance in banana farmworkers in the Trifinio region and sugarcane farmworkers central Guatemala. Farmworkers reporting symptoms that meet the case definition(s) will be tested for Flu A/B/Sars-CoV-2/RSV by nasal swab and/or Dengue by blood sample."
Info_VFinca_defs_eng <- "
#### Definitions

*Acute respiratory infection (ARI):** The initial case definition includes ≥1 of the following symptoms during one or more days of evolution:

- Fever
- Cough
- Earache
- Nasal congestion
- Rhinorrhea
- Sore throat
- Vomiting after coughing
- Wheezing
- Labored, rapid, or shallow breathing

**Arbovirus-like illness (ALI):** 1 or more of the following symptoms during one or more days of evolution (not explained by another etiology):

- Fever
- Rash
- Joint pain
- Conjunctivitis
- Retro-orbital/eye pain
- Headache
- Muscle pain
- Swollen joints
"

# Define any needed functions and variables for BioFire-------------------------
# Function to format date labels in Spanish
format_date_spanish <- function(x) {
  months <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")
  paste(months[as.numeric(format(x, "%m"))], format(x, "\n %Y"), sep = " ")
}
# Vector mapping column names to pathogen names
pathogen_names <- c( # removed dengue
  #"res_dengue" = "Dengue", 
  #"res_dengue_2" = "Dengue",
  "patogenos_positivos_sangre___1" = "Chikungunya",
  "patogenos_positivos_sangre___2" = "Fiebre hemorrágica de Crimean-Congo",
  "patogenos_positivos_sangre___3" = "Dengue",
  "patogenos_positivos_sangre___4" = "Ebola",
  "patogenos_positivos_sangre___5" = "Lassa",
  "patogenos_positivos_sangre___6" = "Marburg",
  "patogenos_positivos_sangre___7" = "West Nile",
  "patogenos_positivos_sangre___8" = "Fiebre amarilla",
  "patogenos_positivos_sangre___9" = "Zika",
  "patogenos_positivos_sangre___10" = "Bacillus anthracis",
  "patogenos_positivos_sangre___11" = "Francisella tularensis",
  "patogenos_positivos_sangre___12" = "Leptospira spp.",
  "patogenos_positivos_sangre___13" = "Salmonella enterica, Typhi",
  "patogenos_positivos_sangre___14" = "Salmonella enterica, Paratyphi A",
  "patogenos_positivos_sangre___15" = "Yersinia pestis",
  "patogenos_positivos_sangre___16" = "Leishmania spp.",
  "patogenos_positivos_sangre___17" = "Plasmodium spp.",
  "patogenos_positivos_sangre___18" = "P. falciparum",
  "patogenos_positivos_sangre___19" = "P. vivax/ovale",
  "patogenos_positivos_hisnaso___1" = "Adenovirus",
  "patogenos_positivos_hisnaso___2" = "Coronavirus HKU1",
  "patogenos_positivos_hisnaso___3" = "Coronavirus NL63",
  "patogenos_positivos_hisnaso___4" = "Coronavirus 229E",
  "patogenos_positivos_hisnaso___5" = "Coronavirus OC43",
  "patogenos_positivos_hisnaso___6" = "Metapneumovirus humano",
  "patogenos_positivos_hisnaso___7" = "Human Rhinovirus/ Enterovirus",
  "patogenos_positivos_hisnaso___8" = "Influenza A",
  "patogenos_positivos_hisnaso___9" = "Influenza A/H1",
  "patogenos_positivos_hisnaso___10" = "Influenza A/H1-2009",
  "patogenos_positivos_hisnaso___11" = "Influenza A/H3",
  "patogenos_positivos_hisnaso___12" = "Influenza B",
  "patogenos_positivos_hisnaso___13" = "Parainfluenza 1",
  "patogenos_positivos_hisnaso___14" = "Parainfluenza 2",
  "patogenos_positivos_hisnaso___15" = "Parainfluenza 3",
  "patogenos_positivos_hisnaso___16" = "Parainfluenza 4",
  "patogenos_positivos_hisnaso___17" = "Virus Sincitial Respiratorio",
  "patogenos_positivos_hisnaso___18" = "Bordetella pertussis",
  "patogenos_positivos_hisnaso___19" = "Chlamydophila pneumonia",
  "patogenos_positivos_hisnaso___20" = "Mycoplasma pneumoniae",
  "patogenos_positivos_hisnaso___21" = "SARS-CoV-2",
  "Negativo_sangre" = "Negativo",
  "Negativo_hisnaso" = "Negativo"
)

columns_of_interest_biofire <- c( # removed dengue
  #"res_dengue",
  #"res_dengue_2",
  "patogenos_positivos_sangre___1",
  "patogenos_positivos_sangre___2",
  "patogenos_positivos_sangre___3",
  "patogenos_positivos_sangre___4",
  "patogenos_positivos_sangre___5",
  "patogenos_positivos_sangre___6",
  "patogenos_positivos_sangre___7",
  "patogenos_positivos_sangre___8",
  "patogenos_positivos_sangre___9",
  "patogenos_positivos_sangre___10",
  "patogenos_positivos_sangre___11",
  "patogenos_positivos_sangre___12",
  "patogenos_positivos_sangre___13",
  "patogenos_positivos_sangre___14",
  "patogenos_positivos_sangre___15",
  "patogenos_positivos_sangre___16",
  "patogenos_positivos_sangre___17",
  "patogenos_positivos_sangre___18",
  "patogenos_positivos_sangre___19",
  "patogenos_positivos_hisnaso___1",
  "patogenos_positivos_hisnaso___2",
  "patogenos_positivos_hisnaso___3",
  "patogenos_positivos_hisnaso___4",
  "patogenos_positivos_hisnaso___5",
  "patogenos_positivos_hisnaso___6",
  "patogenos_positivos_hisnaso___7",
  "patogenos_positivos_hisnaso___8",
  "patogenos_positivos_hisnaso___9",
  "patogenos_positivos_hisnaso___10",
  "patogenos_positivos_hisnaso___11",
  "patogenos_positivos_hisnaso___12",
  "patogenos_positivos_hisnaso___13",
  "patogenos_positivos_hisnaso___14",
  "patogenos_positivos_hisnaso___15",
  "patogenos_positivos_hisnaso___16",
  "patogenos_positivos_hisnaso___17",
  "patogenos_positivos_hisnaso___18",
  "patogenos_positivos_hisnaso___19",
  "patogenos_positivos_hisnaso___20",
  "patogenos_positivos_hisnaso___21",
  "Negativo_sangre",
  "Negativo_hisnaso"
)

# Create list without negatives separated by sample type
columns_sangre <- columns_of_interest_biofire[grep("sangre", # removed dengue
                                                   columns_of_interest_biofire)]
columns_sangre <- columns_sangre[columns_sangre != "Negativo_sangre"]

columns_hisnaso <- columns_of_interest_biofire[grep("hisnaso",
                                                    columns_of_interest_biofire)]
columns_hisnaso <- columns_hisnaso[columns_hisnaso != "Negativo_hisnaso"]

#for report tab
demo_lab_info$f_visita_f <- as.Date(demo_lab_info$f_visita_f)


# Define UI for all tabs------------------------------------------------------------
##### Summary Tab
ui_tab_summary <- function() {
  fluidPage(
    titlePanel(NULL),
    sidebarLayout(
      sidebarPanel(
        width = 2,  # Reduces the width of the sidebar
        radioButtons("language", "Idioma / Language:", 
                     choices = c("Español" = "es", "English" = "en"), 
                     selected = "es")
      ),
      mainPanel(
        uiOutput("summary_content")
      )
    )
  )
}

# Define UI for Biofire Tab
ui_tab3 <- function() { 
  fluidPage(
    titlePanel(""),
    
    sidebarLayout(
      sidebarPanel(
        width = 2,
        radioButtons("language_biofire", "Idioma / Language:", 
                     choices = c("Español" = "es", "English" = "en"), 
                     selected = "es")
      ),
      
      mainPanel(
        # Study information
        h2(textOutput("header_biofire_text"), style = "color: orange;"),
        textOutput("info_biofire_text"),
        br(),
        # Date range input
        dateRangeInput("date_range_input_tab3", "Período del tiempo / Time period:",
                       start = "2020-06-29", end = Sys.Date(), separator = " a "),
        
        # Title and table centered
        div(style = "text-align: center;",
            h3("Paneles de Biofire")
        ),
        div(style = "text-align: center;",
            reactableOutput("table_tab3")
        ),
        
        # Combined plot
        div(style = "text-align: center;", 
            plotOutput("combined_plot_tab3", height = "400px", width = "80%")
        ),
        
        br(),
        
        #  Arbovirus Additional Tests
        div(style = "text-align: center; margin-top: 550px; margin-bottom: 30px;",
            h3("Pruebas Adicionales de Arboviruses")
        ),
        
        div(style = "display: flex; justify-content: center;",
            reactableOutput("arbovirus_table_tab3", width = "80%")
        ),
        
        # Horizontal line for separation
        hr(style = "border-top: 2px solid black; margin-top: 30px; margin-bottom: 30px;"),
        
        # Dengue PCR Section
        div(style = "text-align: center; margin-bottom: 10px;",
            h3("Dengue PCR")
        ),
        div(style = "display: flex; justify-content: center;",
            plotOutput("dengue_pcr_plot_tab3", height = "400px", width = "80%")
        ),
        
        br(),
        
        # Title for Dengue Plot section
        div(style = "text-align: center;", 
            h3("Dengue Pruebas Rápidas")  # Title before Dengue plot
        ),
        
        div(style = "display: flex; justify-content: center;",
            reactableOutput("dengue_table_tab3", width = "80%")
        ),
        br(),
        
        # Buttons to switch dengue test type
        div(style = "text-align: center; margin-bottom: 20px;",
            radioButtons("dengue_test_type", NULL,
                         choices = c("NS1", "IgG", "IgM"),
                         selected = "NS1",
                         inline = TRUE)  # Make buttons horizontal
        ),
        
        # Dengue plot below the line and further down
        div(style = "display: flex; justify-content: center;", 
            plotOutput("dengue_plot_tab3", height = "400px", width = "80%")
        ),
        br(),
        br()
        
      )
    )
  )
}


# Define UI for Tab 4 (GIHSN)
ui_tab4 <- function() { 
  fluidPage(
    titlePanel(""),
    sidebarLayout(
      sidebarPanel(
        # Language selection
        radioButtons("language_gihsn", "Idioma / Language:", 
                     choices = c("Español" = "es", "English" = "en"), 
                     selected = "es"),
        # Date range input
        dateRangeInput("date_range_input_tab4", "Período del tiempo / Time period:",
                       start = Sys.Date() %m-% months(6),
                       end = Sys.Date(), separator = " a "),
        # Dropdown menu for selecting hospital
        radioButtons("hospital", "Hospital:",
                     choices = c("Ambos Hospitales / Overall",
                                 "Hospital de Coatepeque", 
                                 "Hospital de Chimaltenango")
        ),
        class = "sidebar" ),
    
     mainPanel(
          # Study info
           h2(textOutput("header_gihsn_text"), style = "color: orange;"),
           uiOutput("info_gihsn_text"),
           uiOutput("gihsn_note_tab4"),
           br(),
          # Summary cards
          uiOutput("gihsn_cards_week"),
          fluidRow(
            column(6, uiOutput("gihsn_card_tested")),
            column(6, uiOutput("gihsn_card_top_pathogen"))
          ),
          # Incidence plot
          uiOutput("inc_plot_header_tab4"),
          plotlyOutput("inc_plot_tab4", height = "550px"),
          br(), br(),
          # Stacked proportion plot among tested
          uiOutput("stacked_title_tab4"),
          plotlyOutput("stacked_plot_tab4", height = "550px"),
          br(), br(),
          # Symptom incidence plot
          uiOutput("symptom_inc_plot_title_tab4"),
          uiOutput("symptoms_tab4_select_ui"),
          plotlyOutput("symptom_inc_plot_tab4", height = "550px"),
          
          # Definitions 
          uiOutput("gihsn_definitions_ui_1"),
          
          br(), br(),
          class = "content",

        )
      )
    )
}

# Define UI for Tab 4b (GIHSN Pathogen Deep Dive)
ui_tab4b <- function() {
  fluidPage(
    titlePanel(""),
    sidebarLayout(
      sidebarPanel(
        radioButtons("language_tab4b", "Idioma / Language:",
                     choices = c("Español" = "es", "English" = "en"),
                     selected = "es"),
        dateRangeInput("date_range_tab4b", "Período del tiempo / Time period:",
                       start = Sys.Date() %m-% months(6),
                       end = Sys.Date(), separator = " a "),
        selectizeInput("pathogen_tab4b",
                       "Selecciona Patógeno / Select Pathogen:",
                       choices = c(
                         "Influenza A"   = "flua",
                         "Influenza B"   = "flub",
                         "Influenza A&B" = "flu_gen",
                         "SARS-CoV-2"    = "scv2",
                         "RSV"           = "rsv"
                       ),
                       selected = "flua",
                       options = list(dropdownParent = "body")),
                      class = "sidebar" 
      ),
      
      mainPanel(
        h2(textOutput("header_tab4b"), style = "color: orange;"),
        uiOutput("gihsn_note_tab4b"),
        br(),
        ##positivty bar chart
        uiOutput("tab4b_positivity_title"),
        plotlyOutput("positivity_plot_tab4b", height = "550px"),
        br(), br(),
        ##raw and rolling incidence
        uiOutput("tab4b_incidence_title"),
        plotlyOutput("incidence_plot_tab4b", height = "550px"),
        br(), br(),
        ##incidence by hospital
        uiOutput("tab4b_hospital_incidence_title"),
        plotlyOutput("hospital_incidence_plot_tab4b", height = "550px"),
        # Definitions 
        uiOutput("gihsn_definitions_ui_2"),
        
        br(), br(),
        class = "content"  
    
      )
    )
  )
}

# Define UI for Tab 5 (VigiCasa)
ui_tab5 <- function() { 
  fluidPage(
    titlePanel(""),
    sidebarLayout(
      sidebarPanel(
        radioButtons("language_VCasa", "Idioma / Language:", 
                     choices = c("Español" = "es", "English" = "en"), 
                     selected = "es"),
        dateRangeInput("date_range_input_tab5", "Período del tiempo / Time period:",
                       start = Sys.Date() %m-% months(6),
                       end = Sys.Date(), separator = " a "),
        class = "sidebar"  
      ),
      
      mainPanel(
        h2(textOutput("header_VCasa_text"), style = "color: orange;"),
        uiOutput("info_VCasa_text"),
        uiOutput("casa_note_tab5"),
        br(),
        # Summary cards
        uiOutput("casa_cards_week"),
        fluidRow(
          column(4, uiOutput("casa_card_surveilled")),
          column(4, uiOutput("casa_card_tested")),
          column(4, uiOutput("casa_card_top_pathogen"))
        ),
        
        br(),
        ##\ Incidence plot
        uiOutput("inc_plot_header"),
        plotlyOutput("inc_plot_tab5",  height = "550px"),
        
        br(),
        #Stacked plot 
        uiOutput("stacked_plot_header"),
        plotlyOutput("stacked_plot_tab5", height = "550px"),
        
        br(),
        #Incidence plot 
        uiOutput("symptom_inc_plot_header"),
        uiOutput("symptoms_tab5_select_ui"),
        plotlyOutput("symptom_inc_plot_tab5", height = "550px"),
        
        br(),
        hr(),
        uiOutput("info_VCasa_defs"),
        class = "content" 
      )
    )
  )
}

# Define UI for Tab 5b (VigiCasa Pathogen Deep Dive)
ui_tab5b <- function() { 
  fluidPage(
    titlePanel(""),
    sidebarLayout(
      sidebarPanel(
        radioButtons("language_tab5b", "Idioma / Language:", 
                     choices = c("Español" = "es", "English" = "en"), 
                     selected = "es"),
        dateRangeInput("date_range_tab5b", "Período del tiempo / Time period:",
                       start = Sys.Date() %m-% months(6),
                       end = Sys.Date(), separator = " a "),
        selectInput("pathogen_tab5b",
                    "Selecciona Patógeno / Select Pathogen:",
                    choices = c(
                      "Influenza A"    = "flua",
                      "Influenza B"    = "flub",
                      "Influenza A&B"  = "flu_gen",
                      "SARS-CoV-2"     = "scv2",
                      "RSV"            = "rsv",
                      "ARI"            = "ili",
                      "Dengue"         = "deng",
                      "ALI"            = "ali"
                    ),
                    selected = "flua"),
        class = "sidebar" 
      ),
      
      mainPanel(
        h2(textOutput("header_tab5b"), style = "color: orange;"),
        uiOutput("casa_note_tab5b"),
        br(),
        #Positivity bar plot
        uiOutput("tab5b_positivity_title"),
        plotlyOutput("positivity_plot_tab5b", height = "550px"),
        br(),
        #Rolling and raw incidence plot
        uiOutput("tab5b_incidence_title"),
        plotlyOutput("incidence_plot_tab5b", height = "550px"),
        br(),
        #Incidence by age group plot
        uiOutput("tab5b_age_incidence_title"),
        plotlyOutput("age_incidence_plot_tab5b", height = "550px"),
        br(),
        #Incidence by municipio plot
        uiOutput("tab5b_municipio_incidence_title"),
        plotlyOutput("municipio_incidence_plot_tab5b", height = "550px"),
        br(),
        #Incidence by sex plot
        uiOutput("tab5b_sex_incidence_title"),
        plotlyOutput("sex_incidence_plot_tab5b", height = "550px"),
        br(),
        hr(),
        uiOutput("info_VCasa_defs_tab5b"),
        class = "content"
      )
    )
  )
}
# Define UI for Tab 6 (VIGIFINCA)
ui_tab6 <- function() {
  fluidPage(
    titlePanel(""),
    sidebarLayout(
      sidebarPanel(
        # Language selection
        radioButtons("language_VFinca", "Idioma / Language:",
                     choices = c("Español" = "es", "English" = "en"),
                     selected = "es"),
        # Date range input
        dateRangeInput("date_range_input_tab6", "Período del tiempo / Time period:",
                       start = Sys.Date() %m-% months(6),
                       end = Sys.Date(), separator = " a "),
        # Location - the only content filter on this tab
        radioButtons("lugar_tab6", "Lugar:",
                     choices = c(
                       "Banasa"        = "Banasa",
                       "Pantaleon"     = "Pantaleon",
                       "Ambos Sitios"  = "Overall"
                     ),
                     selected = "Overall"),
        class = "sidebar"
      ),
      mainPanel(
        # Study info
        h2(textOutput("header_VFinca_text"), style = "color: orange;"),
        uiOutput("info_VFinca_text"),
        uiOutput("finca_note_tab6"),
        br(),
        # Cards
        uiOutput("finca_cards_week"),
        fluidRow(
          column(6, uiOutput("finca_card_tested")),
          column(6, uiOutput("finca_card_top_pathogen"))
        ),
        # Incidence plot (all pathogens together)
        uiOutput("finca_inc_plot_header"),
        plotlyOutput("inc_plot_tab6", height = "550px"),
        br(), br(),
        # Respiratory stacked bar
        uiOutput("finca_resp_stacked_plot_header"),
        plotlyOutput("resp_stacked_plot_tab6", height = "550px"),
        br(), br(),
        # Dengue stacked bar
        uiOutput("finca_deng_stacked_plot_header"),
        plotlyOutput("deng_stacked_plot_tab6", height = "550px"),
        br(), br(),
        # Respiratory symptom incidence
        uiOutput("finca_symptom_resp_plot_header"),
        uiOutput("symptoms_tab_resp_select_ui"),
        plotlyOutput("symptom_inc_plot_resp", height = "550px"),
        br(), br(),
        # Dengue symptom incidence
        uiOutput("finca_symptom_deng_plot_header"),
        uiOutput("symptoms_tab_deng_select_ui"),
        plotlyOutput("symptom_inc_plot_deng", height = "550px"),
        br(), br(),
        hr(),
        uiOutput("info_VFinca_defs"),
        class = "content"
      )

    )
  )
}

ui_tab6b <- function() {
  fluidPage(  
    titlePanel(""),
    sidebarLayout(
      sidebarPanel(
        radioButtons("language_tab6b", "Idioma / Language:",
                     choices = c("Español" = "es", "English" = "en"),
                     selected = "es"),
        dateRangeInput("date_range_tab6b", "Período del tiempo / Time period:",
                       start = Sys.Date() %m-% months(6),
                       end = Sys.Date(), separator = " a "),
        selectInput("pathogen_tab6b",
                    "Selecciona Patógeno / Select Pathogen:",
                    choices = c(
                      "Influenza A"    = "flua",
                      "Influenza B"    = "flub",
                      "Influenza A&B"  = "flu_gen",
                      "SARS-CoV-2"     = "scv2",
                      "RSV"            = "rsv",
                      "ARI"            = "ili",
                      "Dengue"         = "deng",
                      "ALI"            = "ali"
                    ),
                    selected = "flua"),
        class = "sidebar"  
      ),
      mainPanel(
        #headers
        h2(textOutput("header_tab6b"), style = "color: orange;"),
        uiOutput("finca_note_tab6b"),
        br(),
        #positivity graph
        uiOutput("tab6b_positivity_title"),
        plotlyOutput("positivity_plot_tab6b", height = "550px"),
        br(),
        #incidence plot
        uiOutput("tab6b_incidence_title"),
        plotlyOutput("incidence_plot_tab6b", height = "550px"),
        br(),
        #incidence by farm
        uiOutput("tab6b_lugar_incidence_title"),
        plotlyOutput("lugar_incidence_plot_tab6b", height = "550px"),
        br(),
        class = "content"  
      )
    )
  )
}
#UI for tab report (7)
ui_tab7 <- function() {
  
  fluidPage(
    
    sidebarLayout(
      
      sidebarPanel(
        
        dateRangeInput(
          "cdc_dates",
          "Periodo",
          start = Sys.Date() - 30,
          end = Sys.Date()
        )
        
      ),
      
      mainPanel(
        
        h3("Enrolamiento"),
        
        DTOutput("cdc_tabla_comunidad"),
        br(),
        
        DTOutput("cdc_tabla_participantes"),
        br(),
        
        DTOutput("cdc_tabla_criterios"),
        
        hr(),
        
        h3("Vigilancia Respiratoria"),
        
        DTOutput("cdc_tabla_fichas"),
        br(),
        
        DTOutput("cdc_tabla_lab")
        
      )
      
    )
    
  )
  
}


# Define UI for application
ui <- fluidPage(
  
  tags$head(tags$style(HTML("
    .sidebar {
      position: fixed;
      top: 300px;
      left: 15px;
      width: 300px;
      z-index: 1000;
      overflow-y: auto;
      max-height: calc(100vh - 100px);
      background: #f0f0f0;
      padding-right: 15px;
      padding-left: 15px;
    }
    .content {
      margin-left: 330px;
    }
  "))),
  
  # Application title
  titlePanel("Enfermedades Respiratorias y Febriles en Guatemala"),
  
  # Theme
  theme = shinytheme("united"),
  
  # Main panel content goes here
  tabsetPanel(
    # Define the three tabs
    tabPanel("Introducción", ui_tab_summary()),
    tabPanel("Estudio Biofire", ui_tab3()),
    tabPanel("GIHSN", ui_tab4()),
    tabPanel("GIHSN Pathogen Deep Dive", ui_tab4b()),
    tabPanel("VIGICASA", ui_tab5()),
    tabPanel("VIGICASA Pathogen Deep Dive", ui_tab5b()),
    tabPanel("VIGIFINCA", ui_tab6()),
    tabPanel("VIGIFINCA Pathogen Deep Dive", ui_tab6b()),
    tabPanel("CDC Dashboard", ui_tab7())
  )
)

# Define server logic ----
server <- function(input, output) {
  
  # ----------------------------------------------------------------------------
  #                               SUMMARY/INTRODUCCIÓN
  #----------------------------------------------------------------------------
  output$summary_content <- renderUI({
    if (input$language == "es") {
      tagList(
        h3(strong("Bienvenidos a nuestro Dashboard donde realizamos un seguimiento de las enfermedades respiratorias y febriles en Guatemala")),
        br(),
        p("Nuestros datos se publican semanalmente a partir de nuestros diversos proyectos de vigilancia en trabajadores agrícolas, comunidades y hospitales en el suroeste de Guatemala. Este proyecto es una colaboración entre la Fundación para la Salud Integral de los Guatemaltecos (FUNSALUD) y los Centros para el Control y la Prevención de Enfermedades (CDC). Trabajamos con trabajadores agrícolas de banano y sus familias, trabajadores de caña de azúcar, el Hospital Nacional de Coatepeque, el Hospital Nacional de Chimaltenango, así como con organizaciones a nivel mundial. Los datos de iteraciones anteriores de este estudio se pueden encontrar en https://funsaludinvestigacion.shinyapps.io/archivo_agri_agricasa/"),
        br(),
        img(src = "photos/drone_site_image.png", width = "100%"),
        tags$small(
          tags$a(href = "https://www.npr.org/sections/goatsandsoda/2023/02/19/1153911199/a-kid-in-guatemala-had-a-dream-today-shes-a-disease-detective",
                 tags$em("Luis Echeverria - NPR"), 
                 style = "color: black;", 
                 target = "_blank")
        ),
        br(),
        br(),
        p("FUNSALUD es una colaboración única entre AgroAmerica y la Universidad de Colorado dedicada a servir a las comunidades rurales del suroeste de Guatemala. El sitio ofrece atención clínica, programas de atención primaria en salud en las comunidades y sirve como un centro de investigación científica de clase mundial. FUNSALUD está ubicado entre plantaciones de banano en las tierras bajas de la costa, de la región del Trifinio."),
        br(),
        img(src = "photos/map_image.png", width = "100%"),
        br(),
        br(),
        p("El sitio ha realizado investigaciones durante más de 10 años, centrándose en las enfermedades infecciosas de alta carga regional, específicamente en la vigilancia de enfermedades respiratorias y febriles, en trabajadores agrícolas, hogares de la comunidad y personas hospitalizadas en los centros asistenciales locales. Trabajamos con un laboratorio que funciona principalmente con energía solar, cuenta con las pruebas diagnósticas básicas, capacidad de hacer PCR en tiempo real, serología y secuenciación, así como una variedad de otras pruebas de investigación."),
        br(),
        img(src = "photos/staff_photo_guate.jpg", width = "100%"),
        br(),
        br()
      )
    } else {
      tagList(
        h3("Welcome to our Dashboard tracking respiratory and febrile illnesses in Guatemala"),
        br(),
        p("Our data is published weekly from our various surveillance projects in farm workers, communities and hospitals across southwestern Guatemala. This project is a collaboration between la Fundación para la Salud Integral de los Guatemaltecos (FUNSALUD) and Centers for Disease Control (CDC). We work with banana farmworkers and their families, sugar cane farm workers, the Hospital Nacional de Coatepeque and the Hospital Nacional de Chimaltenango as well as organizations worldwide. Data from previous iterations of this study can be found at https://funsaludinvestigacion.shinyapps.io/archivo_agri_agricasa/"),
        br(),
        img(src = "photos/drone_site_image.png", width = "100%"),
        tags$small(
          tags$a(href = "https://www.npr.org/sections/goatsandsoda/2023/02/19/1153911199/a-kid-in-guatemala-had-a-dream-today-shes-a-disease-detective",
                 tags$em("Luis Echeverria - NPR"), 
                 style = "color: black;", 
                 target = "_blank")
        ),
        br(),
        br(),
        p("FUNSALUD is a unique partnership between AgroAmerica and the University of Colorado dedicated to serving rural communities in southwestern Guatemala. The site provides clinical care, community programs, and serves as a world-class research hub. FUNSALUD is located among the banana plantation in the coastal lowlands of the Trifinio region."),
        br(),
        img(src = "photos/map_image.png", width = "100%"),
        br(),
        br(),
        p("The site has conducted research for over 10+ years focusing primarily on regional high burden infectious diseases, specifically on respiratory and febrile disease surveillance in farm workers, community members and local hospitals. Our class four lab runs primarily on solar power, has basic diagnostic testing, real-time PCR capability, sequencing and serology as well as a variety of other research testing."),
        br(),
        img(src = "photos/staff_photo_guate.jpg", width = "100%"),
        br(),
        br()
      )
    }
  })
  
  # ----------------------------------------------------------------------------
  #                               HEADERS
  #----------------------------------------------------------------------------
  # Translatable headers
  output$header_biofire_text <- renderText({
    if (input$language_biofire == "es") {
      Header_Biofire
    } else {
      Header_Biofire_eng
    }
  })
  
  output$header_gihsn_text <- renderText({
    if (input$language_gihsn == "es") {
      Header_GIHSN
    } else {
      Header_GIHSN_eng
    }
  })
  
  output$header_VCasa_text <- renderText({
    if (input$language_VCasa == "es") {
      Header_VCasa
    } else {
      Header_VCasa_eng
    }
  })
  
  
  
  output$header_VFinca_text <- renderText({
    if (input$language_VFinca == "es") {
      Header_VFinca
    } else {
      Header_VFinca_eng
    }
  })
  
  # --------------------------------------------------------------------------
  #                             BIOFIRE
  # --------------------------------------------------------------------------
  
  # Reactive text output for study information
  output$info_biofire_text <- renderText({
    if (input$language_biofire == "es") {
      Info_Biofire  # Spanish version
    } else {
      Info_Biofire_eng  # English version
    }
  })
  
  # Count the number of positive and negative results for each
  # Calculate total counts of 1s for each column
  biofire_total_tested_pre <- namru_biofire_summary %>%
    group_by(epiweek_recoleccion) %>%
    dplyr::summarise(
      count_sangre_total = sum(result_sangre_complt == 1 | result_sangre_complt == 2, na.rm = TRUE), # removed dengue, check commit 9c2d9d0 for what gabi had, she used "maxes"
      count_nasof_total = sum(result_hispd_nasof == 1 | result_hispd_nasof == 2, na.rm = TRUE)
    )
  
  # Add negative column
  namru_biofire_summary_anonymized_wneg <- namru_biofire_summary %>%
    mutate(Negativo_sangre = ifelse(result_sangre_complt==2, 1, 0), # removed dengue
           Negativo_hisnaso = ifelse(result_hispd_nasof==2, 1, 0))
  
  # Function to create summary dataset for specified columns
  create_individual_summaries <- function(data, columns_to_summarize) {
    summaries <- lapply(columns_to_summarize, function(column) {
      summary <- data %>%
        group_by(epiweek_recoleccion) %>%
        summarise(count = sum(.data[[column]] == 1, na.rm = TRUE))
      names(summary)[2] <- paste("count_", column, sep="")
      return(summary)
    })
    
    # Merge summaries into one dataframe
    summary_data <- Reduce(function(x, y) full_join(x, y, by = "epiweek_recoleccion"), summaries)
    
    return(summary_data)
  }
  
  # Apply counting positive tests by week to all columns of interest
  namru_biofire_summary_counts_premerge <- create_individual_summaries(namru_biofire_summary_anonymized_wneg, columns_of_interest_biofire)
  
  # Add totals
  namru_biofire_summary_counts_pre <- merge(biofire_total_tested_pre, namru_biofire_summary_counts_premerge, by="epiweek_recoleccion", all=TRUE)
  # If epiweek is not recorded, do not count it
  namru_biofire_summary_counts_pre <- namru_biofire_summary_counts_pre %>%
    filter(!is.na(epiweek_recoleccion))
  
  # ISSUE: Including all weeks despite sparse testing
  # List of dates for epiweeks
  # Not all weeks are included, so we need to make a list of all Epiweeks and merge into dataset
  # Define start and end dates
  start_date <- as.Date("2020-06-29")
  end_date <- Sys.Date()
  # Generate sequence of dates from start to end
  all_dates <- seq(start_date, end_date, by = "1 day")
  # Filter for Mondays
  mondays <- all_dates[format(all_dates, "%A") == "Monday"]
  # Convert to format "YYYY-MM-DD"
  mondays <- format(mondays, "%Y-%m-%d")
  all_epiweeks <- tibble("epiweek_recoleccion" = mondays)
  namru_biofire_summary_counts <- merge(namru_biofire_summary_counts_pre,
                                        all_epiweeks, by="epiweek_recoleccion", all=TRUE)
  # Every time there is an NA in the dataset (because we just added a date in), replace with a 0
  namru_biofire_summary_counts[is.na(namru_biofire_summary_counts)] <- 0
  # Do same thing with all tests
  biofire_total_tested <- merge(biofire_total_tested_pre,
                                all_epiweeks, by="epiweek_recoleccion", all=TRUE)
  # Every time there is an NA in the dataset (because we just added a date in), replace with a 0
  biofire_total_tested[is.na(biofire_total_tested)] <- 0
  
  # Get list of column names
  colnames_namru_counts_pre <- colnames(namru_biofire_summary_counts)
  colnames_namru_counts <- setdiff(colnames_namru_counts_pre, c("epiweek_recoleccion"))
  colnames_namru_counts_sangre <- grep("^count_patogenos_positivos_sangre", # removed dengue
                                       colnames_namru_counts, value = TRUE)
  colnames_namru_counts_hisnaso <- grep("^count_patogenos_positivos_hisnaso", 
                                        colnames_namru_counts, value = TRUE)
  colnames_namru_counts_wtotals <- setdiff(colnames_namru_counts, c("epiweek_recoleccion",
                                                                    "count_sangre_total",
                                                                    "count_nasof_total"))
  colnames_namru_counts_wtotals_wneg <- setdiff(colnames_namru_counts, c("epiweek_recoleccion",
                                                                         "count_sangre_total",
                                                                         "count_nasof_total",
                                                                         "count_Negativo_sangre",
                                                                         "count_Negativo_hisnaso"))
  
  
  # Define reactive expression to filter and transform data
  filtered_biofire_data <- reactive({
    # Filter data based on selected date range
    namru_biofire_summary_counts_filtered <- subset(namru_biofire_summary_counts,
                                                    epiweek_recoleccion >= input$date_range_input_tab3[1] &
                                                      epiweek_recoleccion <= input$date_range_input_tab3[2])
    
    # Perform data transformation as needed
    namru_long_data <- namru_biofire_summary_counts_filtered %>%
      tidyr::pivot_longer(cols = colnames_namru_counts_wtotals_wneg, 
                          names_to = "pathogen_code", 
                          values_to = "count",
                          values_drop_na = TRUE) %>%
      mutate(pathogen_code = recode(pathogen_code, !!!setNames(names(pathogen_names), paste0("count_", names(pathogen_names)))),
             `Patógeno` = pathogen_names[as.character(pathogen_code)],
             `Todas pruebas de sangre` = count_sangre_total,
             `Todas pruebas naso/orofaríngeo` = count_nasof_total,
             `Tipo de Muestra` = case_when(
               grepl("sangre", pathogen_code, ignore.case = TRUE) ~ "Sangre", # removed dengue
               grepl("hisnaso", pathogen_code, ignore.case = TRUE) ~ "Naso/orofaríngeo",
               TRUE ~ NA_character_)) %>%
      dplyr::select(-c("count_sangre_total", "count_nasof_total"))
    
    namru_biofire_filtered_df <- namru_long_data %>%
      group_by(Patógeno)%>%
      dplyr::summarize(
        `# Personas Positivas` = sum(count, na.rm=TRUE),
        `Tipo de Muestra` = `Tipo de Muestra`)%>%
      slice(1)
    
    biofire_total_counts_sangre <- sum(namru_biofire_summary_counts_filtered$count_sangre_total,
                                       na.rm=TRUE)
    biofire_total_counts_nasof <- sum(namru_biofire_summary_counts_filtered$count_nasof_total,
                                      na.rm=TRUE)
    
    namru_biofire_filtered_df$`Todas Personas Probadas` <- ifelse(
      namru_biofire_filtered_df$`Tipo de Muestra`=="Sangre",
      biofire_total_counts_sangre,
      ifelse(
        namru_biofire_filtered_df$`Tipo de Muestra`=="Naso/orofaríngeo",
        biofire_total_counts_nasof, NA))
    
    namru_biofire_filtered_df
  })
  
  # Render the table using reactable
  output$table_tab3 <- renderReactable({
    reactable(filtered_biofire_data())
  })
  
  # Create graphs ----------------------------------------------------------------
  
  # Prepare Sample Count Data -----------------------------------------
  # Define reactive expression to filter and transform data
  filtered_biofire_plot_df <- reactive({
    # Filter data based on selected date range
    namru_biofire_summary_counts_filtered <- subset(namru_biofire_summary_counts,
                                                    epiweek_recoleccion >= input$date_range_input_tab3[1] &
                                                      epiweek_recoleccion <= input$date_range_input_tab3[2])
    
    # Perform data transformation as needed
    namru_long_data <- namru_biofire_summary_counts_filtered %>%
      tidyr::pivot_longer(cols = c(colnames_namru_counts_wtotals, count_Negativo_sangre, count_Negativo_hisnaso), 
                          names_to = "pathogen_code", 
                          values_to = "count",
                          values_drop_na = TRUE) %>%
      mutate(pathogen_code = recode(pathogen_code, !!!setNames(names(pathogen_names), paste0("count_", names(pathogen_names)))),
             `Patógeno` = pathogen_names[as.character(pathogen_code)],
             `Todas pruebas de sangre` = count_sangre_total,
             `Todas pruebas naso/orofaríngeo` = count_nasof_total,
             `Tipo de Muestra` = case_when(
               grepl("sangre", pathogen_code, ignore.case = TRUE) ~ "Sangre", # removed dengue
               grepl("hisnaso", pathogen_code, ignore.case = TRUE) ~ "Naso/orofaríngeo",
               TRUE ~ NA_character_)) %>%
      dplyr::select(-c("count_sangre_total", "count_nasof_total"))
    
    namru_long_data
  })
  
  # Create overall count ----------------------------
  filtered_biofire_totals_plot_df <- reactive({
    
    # Filter data based on selected date range
    biofire_total_tested_filtered <- subset(biofire_total_tested,
                                            epiweek_recoleccion >= input$date_range_input_tab3[1] &
                                              epiweek_recoleccion <= input$date_range_input_tab3[2])
    
    biofire_total_tested_filtered
  })
  
  # Create plot -------------------------------------
  # Render plot based on filtered data
  output$combined_plot_tab3 <- renderPlot({
    
    # Plot total number of tests
    # Get filtered totals data
    biofire_total_tested_filtered <- filtered_biofire_totals_plot_df()
    
    # Plot for total tests
    total_biofire_test_plot <- biofire_total_tested_filtered %>%
      mutate(epiweek_recoleccion = as.Date(epiweek_recoleccion))%>%
      ggplot() +
      geom_bar(aes(x = epiweek_recoleccion, y = count_nasof_total),
               stat = "identity",  fill = "royalblue", alpha=0.6, color="black", size = 0.3) +
      geom_bar(aes(x = epiweek_recoleccion, y = count_sangre_total),
               fill = "red", stat = "identity", alpha=0.6, color="black", size = 0.3) +
      theme_classic() +
      labs(
        title = "\n
      \n
      \n
      Número de personas probadas por semana",
        x = "",
        y = ""
      ) +
      scale_y_continuous(breaks = seq(0, max(
        max(biofire_total_tested_filtered$count_nasof_total, na.rm = TRUE),
        max(biofire_total_tested_filtered$count_sangre_total, na.rm = TRUE)
      ),
      by = 1)) +
      theme(axis.line = element_blank(), 
            plot.title = element_text(size = 12, face = "bold", hjust=0.5),  # Adjust title size and style
            axis.title.y = element_text(angle = 0, vjust = 0.5,face = "bold", margin = margin(r = -30)),
            axis.text.x = element_text(size = 12),
            axis.text.y = element_text(size = 12, angle = 0, hjust = 1)  # Adjusted y-axis text size
            #axis.text.x = element_blank(),
            #axis.ticks.x = element_blank()
      )+
      scale_x_date(
        labels = format_date_spanish,
        limits = as.Date(c(input$date_range_input_tab3[1], input$date_range_input_tab3[2])),
        expand = c(0, 0)  # Remove extra space at ends
      )  
    
    # Get filtered data for both Sangre and Naso/orofaríngeo
    filtered_data <- filtered_biofire_plot_df() %>%
      mutate(epiweek_recoleccion = as.Date(epiweek_recoleccion))
    
    # Define colors for each Tipo de Muestra
    color_palette <- c("Naso/orofaríngeo (7)" = "#1e214e",
                       "Naso/orofaríngeo (5)" = "#271c8a",
                       "Naso/orofaríngeo (4)" = "#3706c0",
                       "Naso/orofaríngeo (3)" = "#5339d1",
                       "Naso/orofaríngeo (2)" = "#7599eb",
                       "Naso/orofaríngeo (1)" = "lightblue",
                       "Naso/orofaríngeo (0)" = "white",
                       "Sangre (0)" = "white",
                       "Sangre (1)" = "#fe8181",
                       "Sangre (2)" = "#fe5757",
                       "Sangre (3)" = "#fe2e2e",
                       "Sangre (4)" = "#cb2424",
                       "Sangre (5)" = "#b62020")
    
    # Convert color_palette to a dataframe
    color_palette_df <- data.frame(
      category = names(color_palette),
      color = as.character(color_palette),
      stringsAsFactors = FALSE
    )
    
    filtered_data$forColor <-
      factor(paste0(filtered_data$`Tipo de Muestra`, " (", filtered_data$count , ")"))
    
    # Create a single ggplot object
    tile_plot <- filtered_data %>%
      arrange(`Tipo de Muestra`) %>%
      ggplot(aes(x = epiweek_recoleccion, y = forcats::fct_relevel(`Patógeno`, "Negativo"))) +
      geom_tile(aes(fill = forColor), color='black') +
      facet_wrap(~ `Tipo de Muestra`, ncol = 1, scales = "free_y") +  # Facet by Tipo de Muestra
      labs(
        title="Número de personas con un dado resultado",
        x = "Semana",
        y = "",
        fill= ""
      ) +
      theme_classic() +
      scale_x_date(
        labels = format_date_spanish,
        limits = as.Date(c(input$date_range_input_tab3[1], input$date_range_input_tab3[2])),
        expand = c(0, 0)  # Remove extra space at ends
      ) +
      #scale_fill_gradient(low = "#FFFFFF", high = "#FF0000")+
      theme(
        legend.position = "right",
        plot.title = element_text(size = 12, face = "bold", hjust=0.5),  # Adjust title size and style
        plot.margin = margin(0, 0, 0, 0),
        panel.background = element_rect(fill = 'white'),
        axis.line = element_blank(), 
        axis.text.x = element_text(size = 12),
        plot.background = element_rect(fill = 'white'),
        strip.text = element_text(size = 14, face = "bold"),
        axis.title.y = element_text(angle = 0, vjust = 0.5, face = "bold", margin = margin(r = -10)),
        axis.text.y = element_text(size = 12, angle = 0, hjust = 1)  # Adjusted y-axis text size and color
      )+
      scale_fill_manual(values = color_palette_df$color, breaks = color_palette_df$category)
    
    # Add the total count to the top of the chart
    combined_plot <- total_biofire_test_plot / tile_plot + plot_layout(heights = c(1, 3), widths = c(1, 1))
    
    # Display the combined plot with specified width and height
    combined_plot
  }, height = 900, width = 875) 
  
  # Create OTHER ARBOVIRUS table -------------------------------------
  output$arbovirus_table_tab3 <- renderReactable({
    req(input$date_range_input_tab3)
    
    arbo <- namru_biofire_summary %>%
      filter(epiweek_recoleccion >= input$date_range_input_tab3[1],
             epiweek_recoleccion <= input$date_range_input_tab3[2])
    
    arbovirus_summary <- tibble(
      Patógeno = c("Oropouche", "Otros Arboviruses (FLAV/GRCV/GROV/ALPHA)"),
      `# Personas Positivas` = c(
        sum(arbo$r_oropouche == 1, na.rm = TRUE),
        sum(arbo$r_arbovirus == 1, na.rm = TRUE)
      ),
      `Todas Personas Probadas` = c(
        sum(!is.na(arbo$r_oropouche)),
        sum(!is.na(arbo$r_arbovirus))
      )
    )
    
    reactable(arbovirus_summary, bordered = TRUE, striped = TRUE, highlight = TRUE)
  })
  
  # Create DENGUE PCR graph -------------------------------------
  output$dengue_pcr_plot_tab3 <- renderPlot({
    req(input$date_range_input_tab3)
    
    dengue_pcr <- namru_biofire_summary %>%
      filter(!is.na(r_dengue)) %>%
      mutate(epiweek_recoleccion = as.Date(epiweek_recoleccion)) %>%
      filter(epiweek_recoleccion >= input$date_range_input_tab3[1],
             epiweek_recoleccion <= input$date_range_input_tab3[2])
    
    df_plot <- dengue_pcr %>%
      mutate(
        resultado = case_when(
          r_dengue == 2 ~ "Negativo",
          r_dengue == 4 ~ "DENV-1",
          r_dengue == 5 ~ "DENV-2",
          r_dengue == 6 ~ "DENV-3",
          TRUE ~ "Otro/Desconocido"
        )
      ) %>%
      count(epiweek_recoleccion, resultado) %>%
      tidyr::complete(epiweek_recoleccion, resultado, fill = list(n = 0))
    
    ggplot(df_plot, aes(x = epiweek_recoleccion, y = n, fill = resultado)) +
      geom_bar(stat = "identity") +
      scale_fill_manual(values = c(
        "Negativo" = "#999999",
        "DENV-1" = "#E41A1C",
        "DENV-2" = "#377EB8",
        "DENV-3" = "#4DAF4A",
        "Otro/Desconocido" = "#CCCCCC"
      )) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "1 month") +
      labs(x = "Semana", y = "Número de Casos", fill = "Resultado PCR") +
      theme_minimal() +
      theme(
        legend.position = "bottom",
        axis.text.x = element_text(angle = 45, hjust = 1)
      )
  })
  
  
  # Create DENGUE table -------------------------------------
  output$dengue_table_tab3 <- renderReactable({
    req(input$date_range_input_tab3)
    
    start_date <- input$date_range_input_tab3[1]
    end_date <- input$date_range_input_tab3[2]
    
    filtered_data <- namru_biofire_summary %>%
      filter(epiweek_recoleccion >= start_date & epiweek_recoleccion <= end_date)
    
    dengue_summary <- tibble::tibble(
      `Tipo de Prueba` = c("Dengue NS1", "Dengue IgG", "Dengue IgM"),
      `# Personas Positivas` = c(
        sum(filtered_data$res_dengue == 1, na.rm = TRUE),
        sum(filtered_data$dengue_igg == 1, na.rm = TRUE),
        sum(filtered_data$dengue_igm == 1, na.rm = TRUE)
      ),
      `Todas Personas Probadas` = c(
        sum(!is.na(filtered_data$res_dengue)),
        sum(!is.na(filtered_data$dengue_igg)),
        sum(!is.na(filtered_data$dengue_igm))
      )
    )
    
    reactable::reactable(
      dengue_summary,
      bordered = TRUE,
      striped = TRUE,
      highlight = TRUE,
      pagination = FALSE,
      minRows = nrow(dengue_summary)
    )
  })
  
  # Create DENGUE plot -------------------------------------
  output$dengue_plot_tab3 <- renderPlot({
    start_date <- input$date_range_input_tab3[1]
    end_date <- input$date_range_input_tab3[2]
    test_type <- input$dengue_test_type  # Get selected test type
    
    # Map test type to column name and plot label
    test_column <- dplyr::case_when(
      test_type == "NS1" ~ "res_dengue",
      test_type == "IgG" ~ "dengue_igg",
      test_type == "IgM" ~ "dengue_igm"
    )
    
    # Filter and prepare data
    filtered_data <- namru_biofire_summary %>%
      mutate(epiweek_recoleccion = as.Date(epiweek_recoleccion)) %>%
      filter(epiweek_recoleccion >= as.Date(start_date),
             epiweek_recoleccion <= as.Date(end_date))
    
    if (nrow(filtered_data) == 0 || sum(!is.na(filtered_data[[test_column]])) == 0) {
      plot.new()
      grid::grid.text("No hay datos disponibles para esta selección / No data available for this selection", 
                      x = 0.5, y = 0.5, 
                      gp = grid::gpar(fontsize = 16))
    } else {
      dengue_summary <- filtered_data %>%
        group_by(epiweek_recoleccion) %>%
        summarise(
          total_tested = sum(!is.na(.data[[test_column]])),
          total_pos_dengue = sum(.data[[test_column]] == 1, na.rm = TRUE),
          .groups = "drop"
        )
      
      ggplot(dengue_summary, aes(x = epiweek_recoleccion)) +
        geom_bar(aes(y = total_tested, fill = "Total Muestreados"), stat = "identity", alpha = 0.5) +
        geom_bar(aes(y = total_pos_dengue, fill = "Total Positivos"), stat = "identity") +
        scale_fill_manual(values = c("Total Muestreados" = "grey", "Total Positivos" = "red")) +
        scale_x_date(labels = format_date_spanish,
                     limits = as.Date(c(start_date, end_date)),
                     expand = c(0, 0)) +
        scale_y_continuous(
          breaks = seq(0, ceiling(max(c(dengue_summary$total_tested, dengue_summary$total_pos_dengue))), by = 1),
          labels = scales::comma,
          limits = c(0, NA)
        ) +
        labs(x = "Epiweek", y = "# Muestreados", fill = NULL) +
        theme_minimal() +
        theme(
          legend.position = "top",
          legend.title = element_blank(),
          legend.text = element_text(size = 10),
          panel.grid.major.x = element_blank(),
          panel.grid.minor.x = element_blank(),
          panel.grid.minor.y = element_blank()
        )
    }
  })
  
  
  # --------------------------------------------------------------------------
  #                             GIHSN
  # --------------------------------------------------------------------------
  # Helper to build a styled info note for all studies 
  make_note <- function(md) {
    div(
      style = paste0(
        "background-color: #f7f7f7;",
        "border-left: 4px solid #999;",
        "border-radius: 4px;",
        "padding: 10px 14px;",
        "margin: 10px 0 20px 0;",
        "font-size: 13px;",
        "color: #444;"
      ),
      markdown(md)
    )
  }
  # Reactive text output for study information
  output$info_gihsn_text <- renderUI({
    if (input$language_gihsn == "es") {
      HTML(Info_GIHSN)  
    } else {
      HTML(Info_GIHSN_eng)  
    }
  })
  
  output$inc_plot_header_tab4 <- renderUI({
    h3(if (input$language_gihsn == "es") "GIHSN - Incidencia de Patógenos (Promedio móvil de 3 semanas)" else "GIHSN -Pathogen Incidence (3-week Rolling Average)")
  })
  
  output$stacked_title_tab4 <- renderUI({
    h3(if (input$language_gihsn == "es") "GIHSN - Desglose Semanal de Muestreo (% de Muestreados)" else "GIHSN -Weekly Testing Breakdown (% of Tested)")
  })
  
  output$symptom_inc_plot_title_tab4 <- renderUI({
    h3(if (input$language_gihsn == "es") "GIHSN - Incidencia de Síntomas (Promedio móvil de 3 semanas)" else "GIHSN -Symptom Incidence (3-week Rolling Average)")
  })
  
  gihsn_footnote <- function(es) {
    if (es) {
      "Notas:
      1. Los datos se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana de datos más reciente (promedio móvil de 2 semanas).
      2. Los denominadores se estiman con base en el número estimado de camas disponibles en cada hospital.
      Hospital de Chimaltenango = 232, Hospital de Coatepeque = 152"
    } else {
      "Notes:
      1. Data are displayed as 3-week centered rolling averages with the exception of the most recent week of data (2-week rolling average)
      2. The denominators are estimated based on the estimated number of beds available at each hospital.   
      Hospital de Chimaltenango	= 232,   Hospital de Coatepeque =	152"
    }
  }
  
  gihsn_threshold <- 5
  
  add_gihsn_suppression <- function(df, threshold = gihsn_threshold) {
    df <- df %>%
      mutate(week_start   = as.Date(week_start),
             total_tested = as.numeric(total_tested))
    
    max_week <- max(df$week_start, na.rm = TRUE)
    
    df %>%
      group_by(hospital) %>%
      complete(week_start = seq(min(week_start), max_week, by = "week"),
               fill = list(total_tested = 0)) %>%
      arrange(week_start, .by_group = TRUE) %>%
      mutate(
        small_week     = is.na(total_tested) | total_tested < threshold,
        suppress_hover = small_week |
          lag(small_week,  default = FALSE) |
          lead(small_week, default = FALSE)
      ) %>%
      ungroup()
  }
  
  
  gihsn_inc <- add_gihsn_suppression(gihsn_inc)
  
  gihsn_suppressed_hover <- function(label, week_chr, es) {
    paste0(
      "<b>", label, "</b><br>",
      if (es) "Semana: " else "Week: ", week_chr, "<br>",
      if (es) "<i>Datos suprimidos (menos de 5 personas analizadas)</i>"
      else    "<i>Data suppressed (fewer than 5 people tested)</i>"
    )
  }
  
  filtered_data_gihsn <- reactive({
    req(input$date_range_input_tab4, input$hospital)
    
    start_date <- as.Date(input$date_range_input_tab4[1])
    end_date   <- as.Date(input$date_range_input_tab4[2])
    
    hospital_filter <- if (input$hospital == "Ambos Hospitales / Overall") {
      "Overall"
    } else {
      input$hospital
    }
    gihsn_inc %>%
      mutate(week_start = as.Date(week_start)) %>%
      filter(
        week_start >= start_date,
        week_start <= end_date,
        hospital == .env$hospital_filter
      ) %>%
      mutate(flu_gen_inc_roll = inf_a_pos_inc_roll + inf_b_pos_inc_roll,
             flu_gen_inc = inf_a_pos_inc + inf_b_pos_inc) 
  })
  
  # Helper to build a styled card
  make_card <- function(title, value, subtitle = NULL, color = "#2C7BB6") {
    div(
      style = paste0(
        "background-color: white;",
        "border-left: 5px solid ", color, ";",
        "border-radius: 6px;",
        "padding: 16px 20px;",
        "box-shadow: 0 2px 6px rgba(0,0,0,0.1);",
        "margin-bottom: 16px;",
        "min-height: 150px;"        
      ),
      p(title,   style = "margin: 0 0 4px 0; font-size: 13px; color: #666; text-transform: uppercase; font-weight: 600;"),
      p(value,   style = "margin: 0; font-size: 28px; font-weight: bold; color: #222;"),
      if (!is.null(subtitle)) p(subtitle, style = "margin: 4px 0 0 0; font-size: 12px; color: #888;")
    )
  }
  
  # Reactive: most recent week in filtered range
  gihsn_selected_week_data <- reactive({
    d <- filtered_data_gihsn()
    req(nrow(d) > 0)
    d %>% dplyr::filter(week_start == max(week_start))
  })
  
  output$gihsn_cards_week <- renderUI({
    d  <- gihsn_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_gihsn == "es"
    
    wk <- as.Date(d$week_start)
    date_txt <- if (es) format(wk, "%d/%m/%Y") else format(wk, "%m/%d/%Y")
    
    h4(
      paste0(if (es) "Semana del " else "Week of ", date_txt),
      style = "color: #666; margin-bottom: 10px;"
    )
  })
  
  output$gihsn_card_tested <- renderUI({
    d  <- gihsn_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_gihsn == "es"
    make_card(
      title    = if (es) "Participantes analizados" else "Tested Participants",
      value    = if (isTRUE(d$small_week)) "<5" else scales::comma(d$total_tested),
      subtitle = if (isTRUE(d$small_week)) (if (es) "Datos suprimidos" else "Data suppressed"),
      color    = "#F77F00"
    )
  })
  
  output$gihsn_card_top_pathogen <- renderUI({
    d  <- gihsn_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_gihsn == "es"
    
    if (isTRUE(d$small_week)) {
      return(make_card(
        title    = if (es) "Patógeno Más Común" else "Most Common Pathogen",
        value    = if (es) "Suprimido" else "Suppressed",
        subtitle = if (es) "Menos de 5 personas analizadas" else "Fewer than 5 people tested",
        color    = "#D7191C"
      ))
    }
    
    pathogen_counts <- c(
      "Influenza A" = d$inf_a_pos,
      "Influenza B" = d$inf_b_pos,
      "SARS-CoV-2"  = d$sars_cov2_pos,
      "RSV"         = d$vsr_pos
    )
    top_name  <- names(which.max(pathogen_counts))
    top_count <- max(pathogen_counts, na.rm = TRUE)
    
    make_card(
      title    = if (es) "Patógeno Más Común" else "Most Common Pathogen",
      value    = top_name,
      subtitle = paste0(top_count, if (es) " casos positivos" else " positive cases"),
      color    = "#D7191C"
    )
  })
  
  
  # ---- Graph 1: Rolling incidence by pathogen ---------------------------------
  
  output$inc_plot_tab4 <- renderPlotly({
    es <- input$language_gihsn == "es"
    
    color_map <- c(
      "flu_gen_inc_roll"       = "#E41A1C",
      "inf_a_pos_inc_roll"     = "#FF7F00",
      "inf_b_pos_inc_roll"     = "#984EA3",
      "sars_cov2_pos_inc_roll" = "#377EB8",
      "vsr_pos_inc_roll"       = "#4DAF4A",
      "total_tested_inc_roll"  = "#A65628"
    )
    
    label_map <- c(
      "total_tested_inc_roll"  = "ARI",
      "flu_gen_inc_roll"       = "Influenza A & B",
      "inf_a_pos_inc_roll"     = "Influenza A",
      "inf_b_pos_inc_roll"     = "Influenza B",
      "sars_cov2_pos_inc_roll" = "SARS-CoV-2",
      "vsr_pos_inc_roll"       = "RSV"
    )
    
    pathogens_to_plot <- c("total_tested_inc_roll",
                           "flu_gen_inc_roll",
                           "inf_a_pos_inc_roll",
                           "inf_b_pos_inc_roll",
                           "sars_cov2_pos_inc_roll",
                           "vsr_pos_inc_roll")
    
    plot_data <- filtered_data_gihsn() %>%
      dplyr::select(week_start, denom, denom_roll, total_tested, suppress_hover,
                    inf_a_pos, inf_b_pos, sars_cov2_pos, vsr_pos,
                    all_of(pathogens_to_plot)) %>%
      pivot_longer(
        cols      = all_of(pathogens_to_plot),
        names_to  = "pathogen",
        values_to = "inc_value"
      ) %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        pos_count = case_when(
          pathogen == "flu_gen_inc_roll"       ~ inf_a_pos + inf_b_pos,
          pathogen == "inf_a_pos_inc_roll"     ~ inf_a_pos,
          pathogen == "inf_b_pos_inc_roll"     ~ inf_b_pos,
          pathogen == "sars_cov2_pos_inc_roll" ~ sars_cov2_pos,
          pathogen == "vsr_pos_inc_roll"       ~ vsr_pos,
          pathogen == "total_tested_inc_roll"  ~ total_tested,
          TRUE                                 ~ NA
        ),
        denom_label    = "ARI (tested): ",
        denom_value    = total_tested,
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_value, 2), "<br>",
          if (es) "Pruebas Positivas: " else "Positive Tests: ", pos_count, "<br>",
          denom_label, denom_value, "<br>",
          if (es) "Denominador Estimado: " else "Estimated Denominiator: ", denom
        )
      ) %>%
      mutate(
        hover_text = if_else(suppress_hover,
                             gihsn_suppressed_hover(pathogen_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (path in pathogens_to_plot) {
      df_path    <- plot_data %>% dplyr::filter(pathogen == path)
      is_ari     <- path == "total_tested_inc_roll"
      line_style <- if (is_ari) "dash" else "solid"
      p <- p %>%
        add_trace(
          data      = df_path,
          x         = ~week_start,
          y         = ~inc_value,
          type      = "scatter",
          mode      = "lines+markers",
          name      = label_map[[path]],
          yaxis     = if (is_ari) "y2" else "y",
          line      = list(color = color_map[[path]], width = 2, dash = line_style),
          marker    = list(color = color_map[[path]], size = 5),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title     = if (es) "Pruebas positivas por 1,000 personas" else "Positive Tests per 1,000 People",
          rangemode = "tozero"
        ),
        yaxis2 = list(
          title      = if (es) "IRA (analizados) por 1,000 personas" else "ARI (tested) per 1,000 People",
          overlaying = "y",
          side       = "right",
          showgrid   = FALSE,
          rangemode  = "tozero",
          titlefont  = list(color = color_map[["total_tested_inc_roll"]]),
          tickfont   = list(color = color_map[["total_tested_inc_roll"]])
        ),
        annotations = list(
          list(
            text      = gihsn_footnote(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -150,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.25,
                             xanchor = "left", yanchor = "top", font = list(size = 11)),
        hovermode     = "closest",
        margin        = list(b = 280, t = 40, l = 60, r = 70),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  # ---- Graph 2: GIHSN Pathogen positivity proportions  ---------------------------------
  
  gihsn_footnote_co <- function(es) {
    if (es) {
      "Notas: 1. Se define como coinfección a todo paciente con resultado positivo para al menos 2 de los patógenos
                 para los que fue analizado."
    } else {
      "Notes: 1. Coinfection is defined as any patient who tested positive for at least 2 of the pathogens for which they were tested."
    } }
  
  output$stacked_plot_tab4 <- renderPlotly({
    es <- input$language_gihsn == "es"
    req(input$date_range_input_tab4)
    
    filtered_data <- gihsn_inc %>%
      filter(
        week_start >= as.Date(input$date_range_input_tab4[1]),
        week_start <= as.Date(input$date_range_input_tab4[2])
      ) 
    
    # Apply the hospital filter only if the data has a hospital column
    if ("hospital" %in% names(filtered_data)) {
      hospital_filter <- if (input$hospital == "Ambos Hospitales / Overall") "Overall" else input$hospital
      filtered_data <- filtered_data %>% filter(hospital == .env$hospital_filter)
    }
    
    if (nrow(filtered_data) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    # percentage column -> count column (count is used in the hover text)
    pct_cols   <- c("inf_a_perc", "inf_b_perc", "sars_cov2_perc", 
                    "vsr_perc", "coinfec_perc" , "allneg")
    count_cols <- c(inf_a_perc     = "inf_a_pos_co",
                    inf_b_perc     = "inf_b_pos_co",
                    sars_cov2_perc = "sars_cov2_pos_co",
                    coinfec_perc   = "conif",
                    vsr_perc       = "vsr_pos_co")
    
    color_map <- c(
      "inf_a_perc"     = "#FF7F00",
      "inf_b_perc"     = "#984EA3",
      "sars_cov2_perc" = "#377EB8",
      "coinfec_perc"   = "#652A0E",
      "vsr_perc"       = "#4DAF4A",
      "allneg"         = "#BDBDBD"
    )
    
    label_map <- if (es) {
      c("inf_a_perc" = "Influenza A", "inf_b_perc" = "Influenza B",
        "sars_cov2_perc" = "SARS-CoV-2", "vsr_perc" = "RSV", "coinfec_perc" = "Coinfección",
        "allneg" = "Negativo para Todos")
    } else {
      c("inf_a_perc" = "Influenza A", "inf_b_perc" = "Influenza B",
        "sars_cov2_perc" = "SARS-CoV-2", "vsr_perc" = "RSV", "coinfec_perc" = "Coinfection",
        "allneg" = "Negative for All")
    }
    
    plot_data <- filtered_data %>%
      mutate(neg_count = pmax(total_tested - (inf_a_pos_co + inf_b_pos_co +
                                                sars_cov2_pos_co + vsr_pos_co), 0)) %>%
      select(week_start, total_tested, neg_count, small_week,
             all_of(unname(count_cols)), all_of(pct_cols)) %>%
      pivot_longer(cols = all_of(pct_cols), names_to = "pathogen", values_to = "pct") %>%
      rowwise() %>%
      mutate(count = if (pathogen == "allneg") neg_count else get(count_cols[[pathogen]])) %>%
      ungroup() %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Pruebas positivas: " else "Positive Tests: ", count, "<br>",
          if (es) "% de Muestreados: " else "% of Tested: ", round(pct, 1), "%<br>",
          if (es) "Total Muestreados: " else "Total Tested: ", total_tested
        )
      ) %>%
      mutate(
        hover_text = if_else(small_week,
                             gihsn_suppressed_hover(pathogen_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (path in pct_cols) {
      df_path <- plot_data %>% dplyr::filter(pathogen == path)
      p <- p %>%
        add_trace(
          data         = df_path,
          x            = ~week_start,
          y            = ~pct,
          type         = "bar",
          name         = label_map[[path]],
          marker       = list(color = color_map[[path]]),
          text         = ~hover_text,
          hoverinfo    = "text",
          textposition = "none"
        )
    }
    
    p %>%
      layout(
        barmode = "stack",
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title      = if (es) "% de Personas Muestreadas" else "% of People Tested",
          range      = c(0, 100),
          ticksuffix = "%"
        ),
        annotations = list(
          list(
            text      = gihsn_footnote_co(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -170,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.38),
        hovermode     = "closest",
        margin        = list(b = 240, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  # ---- Graph 3: GIHSN Rolling incidence Symptoms ---------------------------------
  
  gihsn_symptom_vars <- c("both_ilisystemic_malaise", "both_ilisystemic_headache",
                          "both_ilisystemic_myalgia", "both_ilirespiratory_cough",
                          "both_ilirespiratory_sorethroat", "both_ilirespiratory_shortnessbreath",
                          "both_ilirespiratory_wheezing", "both_ilirespiratory_nasalcongestion",
                          "both_othersymptoms_nausea", "both_othersymptoms_diarrhea",
                          "both_othersymptoms_smell", "both_othersymptoms_chestpain", "total_tested")
  
  gihsn_symptom_label_map <- c(
    both_ilisystemic_malaise            = "Malestar General",
    both_ilisystemic_headache           = "Dolor de Cabeza",
    both_ilisystemic_myalgia            = "Dolor Muscular",
    both_ilirespiratory_cough           = "Tos",
    both_ilirespiratory_sorethroat      = "Dolor de Garganta",
    both_ilirespiratory_shortnessbreath = "Dificultad para Respirar",
    both_ilirespiratory_wheezing        = "Silbido al Respirar",
    both_ilirespiratory_nasalcongestion = "Congestión Nasal",
    both_othersymptoms_nausea           = "Náuseas",
    both_othersymptoms_diarrhea         = "Diarrea",
    both_othersymptoms_smell            = "Pérdida del Olfato",
    both_othersymptoms_chestpain        = "Dolor de Pecho",
    total_tested                        = "ARI"
  )
  
  gihsn_symptom_label_map_en <- c(
    both_ilisystemic_malaise            = "Malaise",
    both_ilisystemic_headache           = "Headache",
    both_ilisystemic_myalgia            = "Muscle Pain",
    both_ilirespiratory_cough           = "Cough",
    both_ilirespiratory_sorethroat      = "Sore Throat",
    both_ilirespiratory_shortnessbreath = "Shortness of Breath",
    both_ilirespiratory_wheezing        = "Wheezing",
    both_ilirespiratory_nasalcongestion = "Nasal Congestion",
    both_othersymptoms_nausea           = "Nausea",
    both_othersymptoms_diarrhea         = "Diarrhea",
    both_othersymptoms_smell            = "Loss of Smell",
    both_othersymptoms_chestpain        = "Chest Pain", 
    total_tested                        = "ARI"
  )
  
  gihsn_symptom_color_map <- setNames(
    colorRampPalette(RColorBrewer::brewer.pal(8, "Set2"))(length(gihsn_symptom_vars)),
    gihsn_symptom_vars
  )
  
  output$symptoms_tab4_select_ui <- renderUI({
    es     <- input$language_gihsn == "es"
    labels <- if (es) gihsn_symptom_label_map else gihsn_symptom_label_map_en
    
    selectizeInput(
      "symptoms_tab4",
      if (es) "Síntomas (Promedio móvil de 3 semanas):" else "Symptoms (3-week Rolling Average):",
      choices  = setNames(names(labels), labels),
      selected = c("both_ilirespiratory_cough", "both_ilirespiratory_sorethroat",
                   "both_othersymptoms_chestpain", "both_othersymptoms_diarrhea"),
      multiple = TRUE
    )
  })
  
  output$symptom_inc_plot_tab4 <- renderPlotly({
    es                <- input$language_gihsn == "es"
    selected_symptoms <- input$symptoms_tab4
    
    if (is.null(selected_symptoms) || length(selected_symptoms) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "Selecciona al menos un síntoma" else "Select at least one symptom"))
    }
    
    filtered_data <- filtered_data_gihsn()   # applies date range + hospital
    
    if (nrow(filtered_data) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    roll_cols <- paste0(selected_symptoms, "_inc_roll")
    missing   <- setdiff(c(selected_symptoms, roll_cols), names(filtered_data))
    if (length(missing) > 0) {
      return(plotly_empty() %>% layout(title = paste("Missing columns:", paste(missing, collapse = ", "))))
    }
    
    labels <- if (es) gihsn_symptom_label_map else gihsn_symptom_label_map_en
    
    plot_data <- filtered_data %>%
      select(week_start, denom, suppress_hover,
             all_of(selected_symptoms), all_of(roll_cols)) %>%
      pivot_longer(
        cols      = all_of(roll_cols),
        names_to  = "symptom_col",
        values_to = "inc_value"
      ) %>%
      mutate(
        symptom       = sub("_inc_roll$", "", symptom_col),
        symptom_label = unname(labels[symptom]),
        raw_count     = mapply(function(sym, wk) {
          filtered_data[[sym]][filtered_data$week_start == wk][1]
        }, symptom, week_start),
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", symptom_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_value, 2), "<br>",
          if (es) "Casos: " else "Cases: ", raw_count, "<br>",
          if (es) "Denominador Estimado: " else "Estimated Denominator: ", denom
        )
      ) %>%
      mutate(
        hover_text = if_else(suppress_hover,
                             gihsn_suppressed_hover(symptom_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (sym in selected_symptoms) {
      df_sym <- plot_data %>% dplyr::filter(symptom == sym)
      
      p <- p %>%
        add_trace(
          data      = df_sym,
          x         = ~week_start,
          y         = ~inc_value,
          type      = "scatter",
          mode      = "lines+markers",
          name      = labels[[sym]],
          line      = list(color = gihsn_symptom_color_map[[sym]], width = 2),
          marker    = list(color = gihsn_symptom_color_map[[sym]], size = 5),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis         = list(title = if (es) "Casos por 1,000 Personas" else "Cases per 1,000 People"),
        annotations = list(
          list(
            text      = gihsn_footnote(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -160,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.35, xanchor = "left", yanchor = "top", font = list(size = 11)),
        hovermode     = "closest",
        margin        = list(b = 280, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
 
   output$gihsn_definitions_ui_1 <- renderUI({
    es <- input$language_gihsn == "es"
    markdown(if (es) gihsn_definitions else gihsn_definitions_eng)
  })
  
    # Pivot data for Influenza A subtypes
 #   subtype_data <- data %>%
  #    select(epiweek, year, inf_a_h1n1, inf_a_h3n2, inf_a_nosub) %>%
   #   pivot_longer(cols = c(inf_a_h1n1, inf_a_h3n2, inf_a_nosub), 
    #               names_to = "Subtype", values_to = "Count") %>%
    #  mutate(
     #   Subtype = recode(Subtype,
      #                   inf_a_h1n1 = "A(H1N1)",
      #                   inf_a_h3n2 = "A(H3N2)",
    #                     inf_a_nosub = "Sin subtipificar")
     # )
    
    #ggplot(subtype_data, aes(x = factor(paste(year, epiweek, sep = "-")), y = Count, fill = Subtype)) +
     # geom_bar(stat = "identity") +
      #scale_fill_manual(values = c("A(H1N1)" = "#1b9e77", 
       #                            "A(H3N2)" = "#d95f02", 
        #                           "Sin subtipificar" = "#7570b3")) +
    #  labs(x = "Semana", y = "Casos positivos",
     #      fill = "Subtipo", title = "Subtipos de Influenza A") +
    #  theme_minimal() +
     # theme(axis.text.x = element_text(angle = 45, hjust = 1))

  # --------------------------------------------------------------------------
  #                  GIHSN PATHOGEN DEEP DIVE (tab4b)
  # --------------------------------------------------------------------------
  
  output$header_tab4b <- renderText({
    if (input$language_tab4b == "es") "GIHSN: Análisis Detallado por Patógeno" else "GIHSN: Pathogen Deep Dive"
  })
  
  output$gihsn_note_tab4 <- renderUI({
    make_note(if (input$language_gihsn == "es") gihsn_note else gihsn_note_eng)
  })
  
  output$gihsn_note_tab4b <- renderUI({
    make_note(if (input$language_tab4b == "es") gihsn_note else gihsn_note_eng)
  })
  gihsn_roll_col <- function(p) {
    switch(p,
           "flua"    = "inf_a_pos_inc_roll",
           "flub"    = "inf_b_pos_inc_roll",
           "flu_gen" = "flu_gen_pos_inc_roll",
           "scv2"    = "sars_cov2_pos_inc_roll",
           "rsv"     = "vsr_pos_inc_roll")
  }
  
  gihsn_raw_col <- function(p) {
    switch(p,
           "flua"    = "inf_a_pos_inc",
           "flub"    = "inf_b_pos_inc",
           "flu_gen" = "flu_gen_pos_inc",
           "scv2"    = "sars_cov2_pos_inc",
           "rsv"     = "vsr_pos_inc")
  }
  
  gihsn_pos_count <- function(d, p) {
    switch(p,
           "flua"    = d$inf_a_pos,
           "flub"    = d$inf_b_pos,
           "flu_gen" = d$inf_a_pos + d$inf_b_pos,
           "scv2"    = d$sars_cov2_pos,
           "rsv"     = d$vsr_pos)
  }
  
  gihsn_hospital_colors <- c(
    "Overall"                   = "#000000",
    "Hospital de Coatepeque"    = "#1B9E77",
    "Hospital de Chimaltenango" = "#D95F02"
  )
  
  # Overall (both hospitals) data for graphs 1 and 2
  filtered_tab4b <- reactive({
    req(input$date_range_tab4b, input$pathogen_tab4b)
    p_key <- input$pathogen_tab4b
    
    d <- gihsn_inc %>%
      filter(
        hospital   == "Overall",
        week_start >= as.Date(input$date_range_tab4b[1]),
        week_start <= as.Date(input$date_range_tab4b[2])
      )
    
    d$pos_count <- gihsn_pos_count(d, p_key)
    
    # Use the raw incidence column if it exists; otherwise compute it per 1,000
    raw_col <- gihsn_raw_col(p_key)
    d$inc_raw <- if (raw_col %in% names(d)) {
      d[[raw_col]]
    } else {
      ifelse(d$denom > 0, d$pos_count / d$denom * 1000, NA)
    }
    
    d %>% mutate(week_start_chr = as.character(week_start))
  })
  
  
  # ---- Titles ----------------------------------------------------------------
  
  output$tab4b_positivity_title <- renderUI({
    es    <- input$language_tab4b == "es"
    label <- pathogen_label(input$pathogen_tab4b, es)
    tags$h3(
      if (es) paste("GIHSN - Tasa de Positividad:", label) else paste("GIHSN - Test Positivity: ", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab4b_incidence_title <- renderUI({
    es    <- input$language_tab4b == "es"
    label <- pathogen_label(input$pathogen_tab4b, es)
    tags$h3(
      if (es) paste("GIHSN - Incidencia:", label) else paste("GIHSN - Incidence:", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab4b_hospital_incidence_title <- renderUI({
    es    <- input$language_tab4b == "es"
    label <- pathogen_label(input$pathogen_tab4b, es)
    tags$h3(
      if (es) paste("GIHSN - Incidencia por Hospital (Promedio móvil de 3 semanas) —", label)
      else paste("GIHSN - Incidence by Hospital (3-week Rolling Average) —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  # Tab4b Test positivity bar chart -------------------------------------
  output$positivity_plot_tab4b <- renderPlotly({
    es    <- input$language_tab4b == "es"
    p_key <- input$pathogen_tab4b
    d     <- filtered_tab4b()
    color <- pathogen_color[[p_key]]
    label <- pathogen_label(p_key, es)
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    d <- d %>%
      mutate(
        pct_pos = ifelse(total_tested > 0, round(100 * pos_count / total_tested, 1), NA),
        hover_tested = paste0(
          "<b>", if (es) "Semana:" else "Week:", "</b> ", week_start_chr, "<br>",
          "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested, "<br>",
          "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
          "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
        ),
        hover_pos = paste0(
          "<b>", if (es) "Semana:" else "Week:", "</b> ", week_start_chr, "<br>",
          "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
          "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested, "<br>",
          "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
        )
      ) %>%
      mutate(
        hover_tested = if_else(small_week,
                               gihsn_suppressed_hover(if (es) "Total Muestreados" else "Total Tested",
                                                      week_start_chr, es),
                               hover_tested),
        hover_pos    = if_else(small_week,
                               gihsn_suppressed_hover(label, week_start_chr, es),
                               hover_pos),
        total_tested = if_else(small_week, NA_real_, as.numeric(total_tested)),
        pos_count    = if_else(small_week, NA_real_, as.numeric(pos_count))
      )
    
    plot_ly(d, x = ~week_start) %>%
      add_bars(
        y            = ~total_tested,
        name         = if (es) "Total Muestreados" else "Total Tested",
        marker       = list(color = "grey", opacity = 0.4),
        text         = ~hover_tested,
        hoverinfo    = "text",
        textposition = "none"
      ) %>%
      add_bars(
        y            = ~pos_count,
        name         = if (es) paste("Positivos —", label) else paste("Positive —", label),
        marker       = list(color = color),
        text         = ~hover_pos,
        hoverinfo    = "text",
        textposition = "none"
      ) %>%
      layout(
        barmode = "overlay",
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis         = list(title = if (es) "# Muestreados" else "# Tested"),
        legend        = list(orientation = "h", x = 0, y = -0.25),
        hovermode     = "closest",
        margin        = list(b = 80, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  # ---- Graph 2: Incidence — rolling (solid) + raw weekly (dashed) -------------
  output$incidence_plot_tab4b <- renderPlotly({
    es       <- input$language_tab4b == "es"
    p_key    <- input$pathogen_tab4b
    d        <- filtered_tab4b()
    color    <- pathogen_color[[p_key]]
    label    <- pathogen_label(p_key, es)
    col_roll <- gihsn_roll_col(p_key)
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    if (!(col_roll %in% names(d))) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos aún no disponibles") else paste(label, "- data not yet available")))
    }
    
    d <- d %>%
      mutate(
        inc_roll   = .data[[col_roll]],
        hover_roll = paste0(
          "<b>", label, " — ", if (es) "promedio móvil (3 sem)" else "rolling avg (3-wk)", "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_roll, 2), "<br>",
          if (es) "Denominador Estimado: " else "Estimated Denominator: ", denom_roll
        ),
        hover_raw = paste0(
          "<b>", label, " — ", if (es) "semanal" else "weekly", "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_raw, 2), "<br>",
          if (es) "Pruebas Positivas: " else "Positive Tests: ", pos_count, "<br>",
          if (es) "Denominador Estimado: " else "Estimated Denominator: ", denom
        )
      ) %>%
      mutate(
        hover_roll = if_else(suppress_hover,
                             gihsn_suppressed_hover(
                               paste0(label, " — ", if (es) "promedio móvil (3 sem)" else "rolling avg (3-wk)"),
                               week_start_chr, es),
                             hover_roll),
        hover_raw  = if_else(small_week,
                             gihsn_suppressed_hover(
                               paste0(label, " — ", if (es) "semanal" else "weekly"),
                               week_start_chr, es),
                             hover_raw)
      )
    
    plot_ly(d, x = ~week_start) %>%
      add_trace(
        y         = ~inc_roll,
        type      = "scatter",
        mode      = "lines+markers",
        name      = if (es) paste(label, "— promedio móvil") else paste(label, "— rolling avg"),
        line      = list(color = color, width = 2, dash = "solid"),
        marker    = list(color = color, size = 5),
        text      = ~hover_roll,
        hoverinfo = "text"
      ) %>%
      add_trace(
        y         = ~inc_raw,
        type      = "scatter",
        mode      = "lines+markers",
        name      = if (es) paste(label, "— semanal") else paste(label, "— weekly"),
        line      = list(color = color, width = 2, dash = "dash"),
        marker    = list(color = color, size = 5, symbol = "circle-open"),
        text      = ~hover_raw,
        hoverinfo = "text"
      ) %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(title = if (es) "Casos por 1,000 personas" else "Cases per 1,000 people"),
        annotations = list(
          list(
            text = gihsn_footnote(es),
            x = 0, y = 0,
            xref = "paper", yref = "paper",
            xanchor = "left", yanchor = "top",
            yshift = -140,        
            showarrow = FALSE, align = "left",
            font = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.35),
        hovermode     = "closest",
        margin        = list(b = 260, t = 40, l = 60, r = 20),  
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  # ---- Graph 3: Rolling incidence by hospital ---------------------------------
  output$hospital_incidence_plot_tab4b <- renderPlotly({
    es       <- input$language_tab4b == "es"
    p_key    <- input$pathogen_tab4b
    label    <- pathogen_label(p_key, es)
    col_roll <- gihsn_roll_col(p_key)
    req(input$date_range_tab4b)
    
    if (!(col_roll %in% names(gihsn_inc))) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos aún no disponibles") else paste(label, "- data not yet available")))
    }
    
    d <- gihsn_inc %>%
      filter(
        week_start >= as.Date(input$date_range_tab4b[1]),
        week_start <= as.Date(input$date_range_tab4b[2])
      ) %>%
      mutate(
        inc_roll       = .data[[col_roll]],
        week_start_chr = as.character(week_start)
      )
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    hospital_levels <- c("Overall", "Hospital de Coatepeque", "Hospital de Chimaltenango")
    
    p <- plot_ly()
    
    for (h in hospital_levels) {
      d_h <- filter(d, hospital == h)
      if (nrow(d_h) == 0) next
      
      h_label <- if (h == "Overall") { if (es) "Ambos Hospitales" else "Both Hospitals" } else h
      color   <- gihsn_hospital_colors[[h]]
      
      d_h <- d_h %>%
        mutate(hover_text = paste0(
          "<b>", label, " | ", h_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_roll, 2), "<br>",
          if (es) "Denominador Estimado: " else "Estimated Denominator: ", denom_roll
        )) %>%
        mutate(hover_text = if_else(suppress_hover,
                                    gihsn_suppressed_hover(paste0(label, " | ", h_label),
                                                           week_start_chr, es),
                                    hover_text))
      
      p <- p %>%
        add_trace(
          data        = d_h,
          x           = ~week_start,
          y           = ~inc_roll,
          type        = "scatter",
          mode        = "lines+markers",
          name        = h_label,
          legendgroup = h,
          line        = list(color = color, width = 2, dash = if (h == "Overall") "dash" else "solid"),
          marker      = list(color = color, size = 4),
          text        = ~hover_text,
          hoverinfo   = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(title = if (es) "Casos por 1,000 personas" else "Cases per 1,000 people"),
        annotations = list(
          list(
            text = gihsn_footnote(es),
            x = 0, y = 0,
            xref = "paper", yref = "paper",
            xanchor = "left", yanchor = "top",
            yshift = -160,
            showarrow = FALSE, align = "left",
            font = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.35),
        hovermode     = "closest",
        margin        = list(b = 280, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  output$gihsn_definitions_ui_2 <- renderUI({
    es <- input$language_tab4b == "es"
    markdown(if (es) gihsn_definitions else gihsn_definitions_eng)
  })
  
  # --------------------------------------------------------------------------
  #                             VIGICASA
  # --------------------------------------------------------------------------
  output$info_VCasa_text <- renderUI({
    es <- input$language_VCasa == "es"
    markdown(if (es) Info_VCasa else Info_VCasa_eng)
  })
  
  output$casa_note_tab5 <- renderUI({
    make_note(if (input$language_VCasa == "es") casa_note else casa_note_eng)
  })
  
  output$casa_note_tab5b <- renderUI({
    make_note(if (input$language_tab5b == "es") casa_note else casa_note_eng)
  })
  
  
  output$inc_plot_header <- renderUI({
    h3(if (input$language_VCasa == "es") "VigiCasa - Incidencia de Patógenos (Promedio móvil de 3 semanas / Mensual)" else "VigiCasa - Pathogen Incidence (3-week Rolling Average / Monthly)")
  })
  
  output$stacked_plot_header <- renderUI({
    h3(if (input$language_VCasa == "es") "VigiCasa - Desglose Semanal de Muestreo" else "VigiCasa - Weekly Testing Breakdown")
  })
  
output$symptom_inc_plot_header <- renderUI({
    h3(if (input$language_VCasa == "es")
      "VigiCasa - Incidencia de Síntomas Reportados (Promedio móvil de 3 semanas)"
      else
        "VigiCasa - Reported Symptom Incidence (3-week Rolling Average)")
  })
  casa_threshold <- 5
  
  add_casa_suppression <- function(df, threshold = casa_threshold) {
    has_deng <- "total_tested_deng" %in% names(df)
    
    df <- df %>%
      mutate(week_start = as.Date(week_start),
             tested     = as.numeric(tested))
    if (has_deng) df <- df %>% mutate(total_tested_deng = as.numeric(total_tested_deng))
    
    fill_vals <- list(tested = 0)
    if (has_deng) fill_vals$total_tested_deng <- 0
    
    df <- df %>%
      complete(week_start = seq(min(week_start, na.rm = TRUE), max(week_start, na.rm = TRUE), by = "week"),
               fill = fill_vals) %>%
      arrange(week_start) %>%
      mutate(
        small_week     = is.na(tested) | tested < threshold,
        suppress_hover = small_week |
          lag(small_week,  default = FALSE) |
          lead(small_week, default = FALSE)
      )
    
    if (has_deng) {
      df <- df %>%
        mutate(
          small_week_deng     = is.na(total_tested_deng) | total_tested_deng < threshold,
          suppress_hover_deng = small_week_deng |
            lag(small_week_deng,  default = FALSE) |
            lead(small_week_deng, default = FALSE)
        )
    }
    
    df
  }
  
  vigicasa_inc_month <- vigicasa_inc %>%
    filter(period == "month") %>%
    mutate(month = as.Date(month))
  
  vigicasa_inc    <- add_casa_suppression(vigicasa_inc %>% filter(period == "week"))
  vigicasa_inc_co <- add_casa_suppression(vigicasa_inc_co)
  
  filtered_data_vigicasa_inc <- reactive({
    vigicasa_inc %>%
      filter(
        week_start >= as.Date(input$date_range_input_tab5[1]),
        week_start <= as.Date(input$date_range_input_tab5[2])
      )
  })
  
  filtered_data_vigicasa <- reactive({
    vigicasa_summary %>%
      filter(
        source == "Resp",
        week_start >= input$date_range_input_tab5[1],
        week_start <= input$date_range_input_tab5[2]
      )
  })
  
  # Reactive: most recent week in filtered range
  casa_selected_week_data <- reactive({
    d <- filtered_data_vigicasa_inc()
    req(nrow(d) > 0)
    d %>% dplyr::filter(week_start == max(week_start))
  })
  
  # ---- VigiCASA Cards ------------------------------------------------------------------
  output$casa_cards_week <- renderUI({
    d  <- casa_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_VCasa == "es"
    
    wk <- as.Date(d$week_start)
    date_txt <- if (es) format(wk, "%d/%m/%Y") else format(wk, "%m/%d/%Y")
    
    h4(
      paste0(if (es) "Semana del " else "Week of ", date_txt),
      style = "color: #666; margin-bottom: 10px;"
    )
  })
  
  output$casa_card_surveilled <- renderUI({
    d  <- casa_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_VCasa == "es"
    make_card(
      title    = if (es) "Participantes Vigilados" else "Surveilled Participants",
      value    = scales::comma(d$surveilled),
      subtitle = paste(if (es) "Semana del" else "Week of", as.character(d$week_start)),
      color    = "#2C7BB6"
    )
  })
  
  output$casa_card_tested <- renderUI({
    d  <- casa_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_VCasa == "es"
    make_card(
      title    = if (es) "Participantes Muestreados" else "Tested Participants",
      value    = if (isTRUE(d$small_week)) "<5" else scales::comma(d$tested),
      subtitle = if (isTRUE(d$small_week)) {
        if (es) "Datos suprimidos" else "Data suppressed"
      } else {
        paste0(round(100 * d$tested / d$surveilled, 1), if (es) "% de vigilados" else "% of surveilled")
      },
      color    = "#F77F00"
    )
  })
  
  output$casa_card_top_pathogen <- renderUI({
    d  <- casa_selected_week_data()
    req(nrow(d) > 0)
    es <- input$language_VCasa == "es"
    
    if (isTRUE(d$small_week)) {
      return(make_card(
        title    = if (es) "Patógeno Más Común" else "Most Common Pathogen",
        value    = if (es) "Suprimido" else "Suppressed",
        subtitle = if (es) "Menos de 5 personas muestreadas" else "Fewer than 5 people tested",
        color    = "#D7191C"
      ))
    }
    
    pathogen_counts <- c(
      "Influenza A" = d$inf_a_pos,
      "Influenza B" = d$inf_b_pos,
      "SARS-CoV-2"  = d$sars_cov2_pos,
      "RSV"         = d$vsr_pos
    )
    top_name  <- names(which.max(pathogen_counts))
    top_count <- max(pathogen_counts, na.rm = TRUE)
    
    make_card(
      title    = if (es) "Patógeno Más Común" else "Most Common Pathogen",
      value    = top_name,
      subtitle = paste0(top_count, if (es) " casos positivos" else " positive cases"),
      color    = "#D7191C"
    )
  })
  
  # ---- VigiCASA Graph 1 - Incidence for all pathogens  ------------------------------------------------------------------
  
  footnote_casa <- function(es) {
    if (isTRUE(es)) {
      paste0("Notas:<br>",
             "1. Los datos respiratorios se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana<br>",
             "de datos más reciente (promedio móvil de 2 semanas).<br>",
             "2. El denominador antes del 11-01-2026 es estimado (250); las semanas anteriores a esta fecha corresponden al<br>",
             "período previo al uso del formulario de vigilancia.<br>",
             "3. Dengue y ALI se presentan como valores mensuales (casos por 1,000 personas vigiladas en el mes).")
    } else {
      paste0("Notes:<br>",
             "1. Respiratory data are displayed as 3-week centered rolling averages with the exception of the most recent week<br>",
             "of data (2-week rolling average).<br>",
             "2. The denominator prior to 01-11-2026 is estimated (250); weeks before this date correspond to the period<br>",
             "before the surveillance form was in use.<br>",
             "3. Dengue and ALI are shown as monthly values (cases per 1,000 people surveilled during the month).")
    }
  }
  output$inc_plot_tab5 <- renderPlotly({
    es    <- input$language_VCasa == "es"
    start <- as.Date(input$date_range_input_tab5[1])
    end   <- as.Date(input$date_range_input_tab5[2])
    
    filtered_data <- vigicasa_inc %>%
      filter(week_start >= start, week_start <= end)
    
    month_data <- vigicasa_inc_month %>%
      filter(month >= floor_date(start, "month"), month <= end) %>%
      mutate(month_chr = format(month, "%m/%Y"))
    
    if (nrow(filtered_data) == 0 && nrow(month_data) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    color_map <- c(
      "flu_gen_inc_roll" = "#E41A1C",
      "flua_inc_roll"    = "#FF7F00",
      "flub_inc_roll"    = "#984EA3",
      "scv2_inc_roll"    = "#377EB8",
      "rsv_inc_roll"     = "#4DAF4A",
      "ari_inc_roll"     = "#A65628",
      "deng_inc_roll"    = "#F781BF",
      "ali_inc_roll"     = "#999999"
    )
    
    label_map <- c(
      "ari_inc_roll"     = "ARI",
      "ali_inc_roll"     = if (es) "ALI (mensual)" else "ALI (monthly)",
      "deng_inc_roll"    = if (es) "Dengue (mensual)" else "Dengue (monthly)",
      "flu_gen_inc_roll" = "Influenza A & B",
      "flua_inc_roll"    = "Influenza A",
      "flub_inc_roll"    = "Influenza B",
      "scv2_inc_roll"    = "SARS-CoV-2",
      "rsv_inc_roll"     = "RSV"
    )
    
    weekly_paths <- c("ari_inc_roll", "flu_gen_inc_roll", "flua_inc_roll",
                      "flub_inc_roll", "scv2_inc_roll", "rsv_inc_roll")
    
    # ---- Weekly respiratory (rolling) ----
    resp_plot <- filtered_data %>%
      dplyr::select(week_start, surveilled, inf_a_pos, inf_b_pos, sars_cov2_pos, vsr_pos, tested,
                    suppress_hover, all_of(weekly_paths)) %>%
      pivot_longer(cols = all_of(weekly_paths), names_to = "pathogen", values_to = "inc_value") %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        pos_count = case_when(
          pathogen == "flu_gen_inc_roll" ~ inf_a_pos + inf_b_pos,
          pathogen == "flua_inc_roll"    ~ inf_a_pos,
          pathogen == "flub_inc_roll"    ~ inf_b_pos,
          pathogen == "scv2_inc_roll"    ~ sars_cov2_pos,
          pathogen == "rsv_inc_roll"     ~ vsr_pos,
          pathogen == "ari_inc_roll"     ~ tested,
          TRUE                           ~ NA
        ),
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_value, 2), "<br>",
          if (es) "Pruebas Positivas: " else "Positive Tests: ", pos_count, "<br>",
          if (es) "ARI (muestreados): " else "ARI (tested): ", tested, "<br>",
          if (es) "Vigilados: " else "Surveilled: ", surveilled
        ),
        hover_text = if_else(suppress_hover,
                             gihsn_suppressed_hover(pathogen_label, week_start_chr, es),
                             hover_text)
      ) %>%
      dplyr::select(x_date = week_start, pathogen, inc_value, hover_text)
    
    # ---- Monthly dengue / ALI ----
    arbo_plot <- bind_rows(lapply(c("deng", "ali"), function(k) {
      path <- paste0(k, "_inc_roll")
      lbl  <- label_map[[path]]
      pos  <- casa_pos_count(month_data, k)
      tst  <- casa_tested_count(month_data, k)
      month_data %>%
        mutate(
          pathogen   = path,
          inc_value  = .data[[pathogen_inc_month_col(k)]],
          hover_text = paste0(
            "<b>", lbl, "</b><br>",
            if (es) "Mes: " else "Month: ", month_chr, "<br>",
            if (es) "Incidencia (por 1,000 por mes): " else "Incidence (per 1,000 per month): ",
            round(inc_value, 2), "<br>",
            casa_count_lines(if (k == "deng") pos else NA, tst, es),
            if (es) "Vigilados (mes): " else "Surveilled (month): ", surveilled_month
          ),
          hover_text = if_else(small_month_deng,
                               suppressed_hover_month(lbl, month_chr, es),
                               hover_text)
        ) %>%
        dplyr::select(x_date = month, pathogen, inc_value, hover_text)
    }))
    
  
    
    plot_data <- bind_rows(resp_plot, arbo_plot)
    
    pathogens_to_plot <- c("ari_inc_roll", "ali_inc_roll", "flu_gen_inc_roll", "flua_inc_roll",
                           "flub_inc_roll", "scv2_inc_roll", "rsv_inc_roll", "deng_inc_roll")
    y2_paths <- c("ari_inc_roll", "ali_inc_roll")
    
    p <- plot_ly()
    
    for (path in pathogens_to_plot) {
      df_path <- plot_data %>% dplyr::filter(pathogen == path)
      if (nrow(df_path) == 0) next
      line_style <- if (path %in% c("ari_inc_roll", "ali_inc_roll")) "dash" else "solid"
      
      p <- p %>%
        add_trace(
          data      = df_path,
          x         = ~x_date,
          y         = ~inc_value,
          type      = "scatter",
          mode      = "lines+markers",
          name      = label_map[[path]],
          yaxis     = if (path %in% y2_paths) "y2" else "y",
          line      = list(color = color_map[[path]], width = 2, dash = line_style),
          marker    = list(color = color_map[[path]], size = 5),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Fecha" else "Date",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title     = if (es) "Pruebas Positivas por 1,000 Personas" else "Positive Tests per 1,000 People",
          rangemode = "tozero"
        ),
        yaxis2 = list(
          title      = if (es) "ARI / ALI (muestreados) por 1,000 Personas" else "ARI / ALI (tested) per 1,000 People",
          overlaying = "y",
          side       = "right",
          showgrid   = FALSE,
          rangemode  = "tozero",
          titlefont  = list(color = "#555555"),
          tickfont   = list(color = "#555555")
        ),
        annotations = list(
          list(
            text      = footnote_casa(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -160,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.35,
                             xanchor = "left", yanchor = "top", font = list(size = 11)),
        hovermode     = "closest",
        margin        = list(b = 290, t = 40, l = 60, r = 70),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  # closes inc_plot_tab5
  
  
  # ---- VigiCASA Graph 2 - Pathogen positivty stacked plot  ------------------------------------------------------------------
  
    
    
    
  casa_footnote_co <- function(es) {
    if (isTRUE(es)) {
      "Notas: Se define como coinfección a todo paciente con resultado positivo para al menos 2 de los patógenos para los que fue analizado."
    } else {
      "Notes: Coinfection is defined as any patient who tested positive for at least 2 of the pathogens for which they were tested."
    }
  }
  
  output$stacked_plot_tab5 <- renderPlotly({
    es <- input$language_VCasa == "es"
    
    filtered_data <- vigicasa_inc_co %>%
      filter(
        week_start >= as.Date(input$date_range_input_tab5[1]),
        week_start <= as.Date(input$date_range_input_tab5[2])
      ) %>%
      mutate(
        neg_all = tested - (inf_a_pos + inf_b_pos + sars_cov2_pos + vsr_pos + coinfec),
        neg_all = ifelse(neg_all < 0, 0, neg_all)
      )
    
    if (nrow(filtered_data) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    color_map <- c(
      "inf_a_pos"     = "#FF7F00",
      "inf_b_pos"     = "#984EA3",
      "sars_cov2_pos" = "#377EB8",
      "vsr_pos"       = "#4DAF4A",
      "coinfec"       = "#652A0E",
      "neg_all"       = "#BDBDBD"
    )
    
    label_map <- if (es) {
      c("inf_a_pos" = "Influenza A", "inf_b_pos" = "Influenza B",
        "sars_cov2_pos" = "SARS-CoV-2", "vsr_pos" = "RSV", "coinfec" = "Coinfección",
        "neg_all" = "Negativo para Todos")
    } else {
      c("inf_a_pos" = "Influenza A", "inf_b_pos" = "Influenza B",
        "sars_cov2_pos" = "SARS-CoV-2", "vsr_pos" = "RSV", "coinfec" = "Coinfection",
        "neg_all" = "Negative for All")
    }
    
    pathogens <- c("inf_a_pos", "inf_b_pos", "sars_cov2_pos", "vsr_pos", "coinfec", "neg_all")
    
    plot_data <- filtered_data %>%
      select(week_start, tested, small_week, all_of(pathogens)) %>%
      pivot_longer(cols = all_of(pathogens), names_to = "pathogen", values_to = "count") %>%
      group_by(week_start) %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        pct            = ifelse(tested > 0, count / tested * 100, 0),
        week_start_chr = as.character(week_start),
        hover_text     = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Cantidad: " else "Count: ", count, "<br>",
          if (es) "% de Muestreados: " else "% of Tested: ", round(pct, 1), "%<br>",
          if (es) "Total Muestreados: " else "Total Tested: ", tested
        )
      ) %>%
      ungroup() %>%
      mutate(
        hover_text = if_else(small_week,
                             gihsn_suppressed_hover(pathogen_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (path in pathogens) {
      df_path <- plot_data %>% dplyr::filter(pathogen == path)
      p <- p %>%
        add_trace(
          data         = df_path,
          x            = ~week_start,
          y            = ~pct,
          type         = "bar",
          name         = label_map[[path]],
          marker       = list(color = color_map[[path]]),
          text         = ~hover_text,
          hoverinfo    = "text",
          textposition = "none"       
        )
    }
    
    p %>%
      layout(
        barmode = "stack",
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title      = if (es) "% de Personas Muestreadas" else "% of People Tested",
          range      = c(0, 100),
          ticksuffix = "%"
        ),
        annotations = list(
          list(
            text      = casa_footnote_co(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -150,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.25),
        hovermode     = "closest",
        margin        = list(b = 230, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  
  
  # ---- VigiCASA Graph 3 - Symptom Incidence plot  ------------------------------------------------------------------
  casa_footnote_symptoms <- function(es) {
    if (isTRUE(es)) {
      paste0("Notas:<br>",
             "1. Los datos se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana de datos<br>",
             "más reciente (promedio móvil de 2 semanas).<br>",
             "2. No hay datos disponibles antes del 11-01-2026 (18-01-2026 para los promedios móviles) porque estos datos se<br>",
             "recopilan mediante el formulario de vigilancia, que comenzó a usarse en esa fecha.<br>",
             "3. ILI (enfermedad tipo influenza): requiere fiebre más tos y/o dolor de garganta.")
    } else {
      paste0("Notes:<br>",
             "1. Data are displayed as 3-week centered rolling averages with the exception of the most recent week of data<br>",
             "(2-week rolling average).<br>",
             "2. No data are available prior to 01-11-2026 (01-18-2026 for rolling averages) because these data are<br>",
             "collected using the surveillance form, which began on that date.<br>",
             "3. ILI (influenza-like illness): requires fever plus cough and/or sore throat.")
    }
  }
  
  symptom_vars <- c(
    "fiebre", "tos", "dolor_oido", "congestion_nasal", "escurrimiento_nasal",
    "dolor_garganta", "vomito_despues", "silbido_respiro", "dificultad_respirar",
    "dolor_muscular", "dolor_cabeza", "dolor_articular", "sarpullido", "ojos_rojos",
    "articulares_hinchados", "dolor_ojos", "diarrea", "fatiga", "perdida_peso",
    "convulsiones", "labios_azules", "perdida_gusto", "dolor_cuerpo", "dolor_hueso",
    "irritabilidad", "letargo", "dificultad_comer", "ili"
  )
  
  symptom_label_map <- c(
    fiebre                = "Fiebre",
    tos                   = "Tos",
    dolor_oido            = "Dolor de Oído",
    congestion_nasal      = "Congestión Nasal",
    escurrimiento_nasal   = "Escurrimiento Nasal",
    dolor_garganta        = "Dolor de Garganta",
    vomito_despues        = "Vómito",
    silbido_respiro       = "Silbido al Respirar",
    dificultad_respirar   = "Dificultad para Respirar",
    dolor_muscular        = "Dolor Muscular",
    dolor_cabeza          = "Dolor de Cabeza",
    dolor_articular       = "Dolor Articular",
    sarpullido            = "Sarpullido",
    ojos_rojos            = "Ojos Rojos",
    articulares_hinchados = "Articulaciones Hinchadas",
    dolor_ojos            = "Dolor de Ojos",
    diarrea               = "Diarrea",
    fatiga                = "Fatiga",
    perdida_peso          = "Pérdida de Peso",
    convulsiones          = "Convulsiones",
    labios_azules         = "Labios Azules",
    perdida_gusto         = "Pérdida del Gusto",
    dolor_cuerpo          = "Dolor de Cuerpo",
    dolor_hueso           = "Dolor de Hueso",
    irritabilidad         = "Irritabilidad",
    letargo               = "Letargo",
    dificultad_comer      = "Dificultad para Comer",
    ili                   = "ILI",
    ari                   = "IRA"
  )
  
  symptom_label_map_en <- c(
    fiebre                = "Fever",
    tos                   = "Cough",
    dolor_oido            = "Ear Pain",
    congestion_nasal      = "Nasal Congestion",
    escurrimiento_nasal   = "Runny Nose",
    dolor_garganta        = "Sore Throat",
    vomito_despues        = "Vomiting",
    silbido_respiro       = "Wheezing",
    dificultad_respirar   = "Difficulty Breathing",
    dolor_muscular        = "Muscle Pain",
    dolor_cabeza          = "Headache",
    dolor_articular       = "Joint Pain",
    sarpullido            = "Rash",
    ojos_rojos            = "Red Eyes",
    articulares_hinchados = "Swollen Joints",
    dolor_ojos            = "Eye Pain",
    diarrea               = "Diarrhea",
    fatiga                = "Fatigue",
    perdida_peso          = "Weight Loss",
    convulsiones          = "Convulsions",
    labios_azules         = "Blue Lips",
    perdida_gusto         = "Loss of Taste",
    dolor_cuerpo          = "Body Pain",
    dolor_hueso           = "Bone Pain",
    irritabilidad         = "Irritability",
    letargo               = "Lethargy",
    dificultad_comer      = "Difficulty Eating",
    ili                   = "ILI",
    ari                   = "ARI"
  )
  
  symptom_color_map <- setNames(
    colorRampPalette(RColorBrewer::brewer.pal(8, "Set2"))(length(symptom_vars)),
    symptom_vars
  )
  symptom_color_map <- c(symptom_color_map, ari = "#A65628")
  
  
  output$symptoms_tab5_select_ui <- renderUI({
    es <- input$language_VCasa == "es"
    labels <- if (es) symptom_label_map else symptom_label_map_en
    
    selectizeInput(
      "symptoms_tab5",
      if (es) "Síntomas / Symptoms (Promedio móvil de 3 semanas):" else "Symptoms (3-week Rolling Average):",
      choices  = setNames(names(labels), labels),
      selected = c("fiebre", "tos", "congestion_nasal", "dolor_garganta", "diarrea", "fatiga", "ili"),
      multiple = TRUE
    )
  })
  
  output$symptom_inc_plot_tab5 <- renderPlotly({
    es <- input$language_VCasa == "es"
    selected_symptoms <- input$symptoms_tab5
    
    if (is.null(selected_symptoms) || length(selected_symptoms) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "Selecciona al menos un síntoma" else "Select at least one symptom"))
    }
    
    filtered_data <- symptom_incidence %>%
      mutate(week_start = as.Date(week_start)) %>%
      left_join(
        vigicasa_inc %>% dplyr::select(week_start, ari = tested, ari_inc_roll, suppress_hover),
        by = "week_start"
      ) %>%
      mutate(suppress_hover = coalesce(suppress_hover, TRUE)) %>%
      filter(
        week_start >= as.Date(input$date_range_input_tab5[1]),
        week_start <= as.Date(input$date_range_input_tab5[2])
      )
    
    if (nrow(filtered_data) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    roll_cols <- paste0(selected_symptoms, "_inc_roll")
    labels <- if (es) symptom_label_map else symptom_label_map_en
    
    plot_data <- filtered_data %>%
      select(week_start, surveilled, suppress_hover, all_of(selected_symptoms), all_of(roll_cols)) %>%
      pivot_longer(
        cols      = all_of(roll_cols),
        names_to  = "symptom_col",
        values_to = "inc_value"
      ) %>%
      mutate(
        symptom       = sub("_inc_roll$", "", symptom_col),
        symptom_label = unname(labels[symptom]),
        raw_count     = mapply(function(sym, wk) {
          filtered_data[[sym]][filtered_data$week_start == wk][1]
        }, symptom, week_start),
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", symptom_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_value, 2), "<br>",
          if (es) "Casos: " else "Cases: ", raw_count, "<br>",
          if (es) "Vigilados: " else "Surveilled: ", surveilled
        )
      ) %>%
      mutate(
        hover_text = if_else(suppress_hover,
                             gihsn_suppressed_hover(symptom_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (sym in selected_symptoms) {
      df_sym <- plot_data %>% dplyr::filter(symptom == sym)
      
      p <- p %>%
        add_trace(
          data      = df_sym,
          x         = ~week_start,
          y         = ~inc_value,
          type      = "scatter",
          mode      = "lines+markers",
          name      = labels[[sym]],
          line      = list(color = symptom_color_map[[sym]], width = 2),
          marker    = list(color = symptom_color_map[[sym]], size = 5),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis         = list(
          title = if (es) "Casos por 1,000 Personas" else "Cases per 1,000 People"
        ),
        annotations   = list(
          list(
            text      = casa_footnote_symptoms(es),
            x         = 0,
            y         = -0.35,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.25, xanchor = "left", yanchor = "top", font = list(size = 11)),
        hovermode     = "closest",
        margin        = list(b = 200, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  # ---- VigiCASA Definitions ------------------------------------------------------------------
  
  casa_defs_ui <- function(es) {
    tagList(
      tags$style(HTML("
      .small-defs, .small-defs p, .small-defs li, .small-defs strong {
        font-size: 12px !important;
      }
    ")),
      div(
        class = "small-defs",
        markdown(if (es) Info_VCasa_defs else Info_VCasa_defs_eng)
      )
    )
  }
  
  output$info_VCasa_defs       <- renderUI(casa_defs_ui(input$language_VCasa == "es"))
  output$info_VCasa_defs_tab5b <- renderUI(casa_defs_ui(input$language_tab5b == "es"))
  
  # --------------------------------------------------------------------------
  #                        TAB 5b - VIGICASA PATHOGEN DEEP DIVE
  # --------------------------------------------------------------------------
  
  output$header_tab5b <- renderText({
    es <- input$language_tab5b == "es"
    if (es) "VigiCasa: Análisis Detallado por Patógeno" else "VigiCasa: Pathogen Deep Dive"
  })
  
  output$tab5b_positivity_title <- renderUI({
    es      <- input$language_tab5b == "es"
    p_key   <- input$pathogen_tab5b
    label   <- pathogen_label(p_key, es)
    monthly <- p_key %in% c("deng", "ali")
    tags$h3(
      if (es) paste(if (monthly) "VigiCasa - Tasa de Positividad (Mensual) —" else "VigiCasa - Tasa de Positividad —", label)
      else    paste(if (monthly) "VigiCasa - Test Positivity (Monthly) —" else "VigiCasa - Test Positivity —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab5b_incidence_title <- renderUI({
    es      <- input$language_tab5b == "es"
    p_key   <- input$pathogen_tab5b
    label   <- pathogen_label(p_key, es)
    monthly <- p_key %in% c("deng", "ali")
    tags$h3(
      if (es) paste(if (monthly) "VigiCasa - Incidencia (Mensual) —" else "VigiCasa - Incidencia —", label)
      else paste(if (monthly) "VigiCasa - Incidence (Monthly) —" else "VigiCasa - Incidence —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab5b_age_incidence_title <- renderUI({
    es    <- input$language_tab5b == "es"
    label <- pathogen_label(input$pathogen_tab5b, es)
    tags$h3(
      if (es) paste("VigiCasa - Incidencia por Grupo de Edad (Mensual) —", label)
      else paste("VigiCasa - Incidence by Age Group (Monthly) —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab5b_municipio_incidence_title <- renderUI({
    es      <- input$language_tab5b == "es"
    p_key   <- input$pathogen_tab5b
    label   <- pathogen_label(p_key, es)
    monthly <- p_key %in% c("deng", "ali")
    tags$h3(
      if (es) paste(if (monthly) "VigiCasa - Incidencia por Municipio (Mensual) —"
                    else "VigiCasa - Incidencia por Municipio (Promedio móvil de 3 semanas) —", label)
      else paste(if (monthly) "VigiCasa - Incidence by Municipality (Monthly) —"
                 else "VigiCasa - Incidence by Municipality (3-week Rolling Average) —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab5b_sex_incidence_title <- renderUI({
    es      <- input$language_tab5b == "es"
    p_key   <- input$pathogen_tab5b
    label   <- pathogen_label(p_key, es)
    monthly <- p_key %in% c("deng", "ali")
    tags$h3(
      if (es) paste(if (monthly) "VigiCasa - Incidencia por Sexo (Mensual) —"
                    else "VigiCasa - Incidencia por Sexo (Promedio móvil de 3 semanas) —", label)
      else paste(if (monthly) "VigiCasa - Incidence by Sex (Monthly) —"
                 else "VigiCasa - Incidence by Sex (3-week Rolling Average) —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  pathogen_pos_col <- function(p) {
    switch(p,
           "flua"    = "inf_a_pos",
           "flub"    = "inf_b_pos",
           "flu_gen" = NULL,
           "scv2"    = "sars_cov2_pos",
           "rsv"     = "vsr_pos",
           "ili"     = "tested",
           "deng"    = NULL,
           "ali"     = NULL
    )
  }
  
  pathogen_neg_col <- function(p) {
    switch(p,
           "flua"    = "inf_a_neg",
           "flub"    = "inf_b_neg",
           "flu_gen" = NULL,
           "scv2"    = "sars_cov2_neg",
           "rsv"     = "vsr_neg",
           "ili"     = NULL,
           "deng"    = NULL,
           "ali"     = NULL
    )
  }
  
  pathogen_inc_roll_col <- function(p) {
    switch(p,
           "flua"    = "flua_inc_roll",
           "flub"    = "flub_inc_roll",
           "flu_gen" = "flu_gen_inc_roll",
           "scv2"    = "scv2_inc_roll",
           "rsv"     = "rsv_inc_roll",
           "ili"     = "ari_inc_roll",
           "ari"     = "ari_inc_roll",
           "deng"    = "deng_inc_roll",
           "ali"     = "ali_inc_roll"
    )
  }
  
  pathogen_inc_col <- function(p) {
    switch(p,
           "flua"    = "flua_inc",
           "flub"    = "flub_inc",
           "flu_gen" = "flu_gen_inc",
           "scv2"    = "scv2_inc",
           "rsv"     = "rsv_inc",
           "ili"     = "ari_inc",
           "deng"    = "deng_inc",
           "ali"     = "ali_inc"
    )
  }
  
  pathogen_inc_month_col <- function(p) {
    switch(p,
           "flua"    = "flua_inc_month",
           "flub"    = "flub_inc_month",
           "flu_gen" = "flu_gen_inc_month",
           "scv2"    = "scv2_inc_month",
           "rsv"     = "rsv_inc_month",
           "ili"     = "ari_inc_month",
           "deng"    = "deng_inc_month",
           "ali"     = "ali_inc_month"
    )
  }
  
  pathogen_label <- function(p, es) {
    labels <- c(flua = "Influenza A", flub = "Influenza B", flu_gen = "Influenza A&B",
                scv2 = "SARS-CoV-2", rsv = "RSV", ili = "ARI", deng = "Dengue", ali = "ALI")
    labels[[p]]
  }
  
  pathogen_color <- c(
    flua    = "#FF7F00",
    flub    = "#984EA3",
    flu_gen = "#E41A1C",
    scv2    = "#377EB8",
    rsv     = "#4DAF4A",
    ili     = "#A65628",
    deng    = "#F781BF",
    ali     = "#999999"
  )
  
  pathogen_tab5b_to_pos_col <- function(p) {
    switch(p,
           "flua" = "inf_a_pos",
           "flub" = "inf_b_pos",
           "scv2" = "sars_cov2_pos",
           "rsv"  = "vsr_pos",
           "deng" = "deng_pos",
           NULL
    )
  }
  
  casa_pos_count <- function(d, p_key) {
    get_col <- function(nm) if (nm %in% names(d)) as.numeric(d[[nm]]) else rep(NA_real_, nrow(d))
    switch(p_key,
           "flua"    = get_col("inf_a_pos"),
           "flub"    = get_col("inf_b_pos"),
           "flu_gen" = get_col("inf_a_pos") + get_col("inf_b_pos"),
           "scv2"    = get_col("sars_cov2_pos"),
           "rsv"     = get_col("vsr_pos"),
           "ili"     = get_col("tested"),
           "deng"    = get_col("deng_pos"),
           "ali"     = get_col("total_tested_deng"),
           rep(NA_real_, nrow(d)))
  }
  
  casa_tested_count <- function(d, p_key) {
    col <- if (p_key %in% c("deng", "ali")) "total_tested_deng" else "tested"
    if (col %in% names(d)) as.numeric(d[[col]]) else rep(NA_real_, nrow(d))
  }
  
  casa_count_lines <- function(pos, tested, es) {
    paste0(
      ifelse(is.na(pos), "",
             paste0(if (es) "Pruebas Positivas: " else "Positive Tests: ", pos, "<br>")),
      ifelse(is.na(tested), "",
             paste0(if (es) "Total Muestreados: " else "Total Tested: ", tested, "<br>"))
    )
  }
  
  suppressed_hover_month <- function(label, month_chr, es) {
    paste0(
      "<b>", label, "</b><br>",
      if (es) "Mes: " else "Month: ", month_chr, "<br>",
      if (es) "<i>Datos suprimidos (menos de 5 personas analizadas)</i>"
      else    "<i>Data suppressed (fewer than 5 people tested)</i>"
    )
  }
  
  month_xaxis <- function(es) {
    list(title = if (es) "Mes" else "Month", type = "date", tickformat = "%b %Y",
         dtick = "M1", tickangle = -45, tickfont = list(size = 10))
  }
  
  week_xaxis <- function(es) {
    list(title = if (es) "Semana" else "Week", type = "date", tickformat = "%b %Y",
         dtick = "M1", tickangle = -45, tickfont = list(size = 10))
  }
  
  municipio_label_map <- c(
    "1" = "Coatepeque",
    "2" = "La Blanca",
    "3" = "Caballo Blanco - (Valle Lirio)"
  )
  
  municipio_label <- function(code) {
    code_chr <- as.character(code)
    if (!is.na(code_chr) && code_chr %in% names(municipio_label_map)) {
      municipio_label_map[[code_chr]]
    } else {
      code_chr
    }
  }
  
  add_strata_suppression <- function(df, group_var, count_col = "tested", threshold = casa_threshold) {
    df <- df %>% mutate(week_start = as.Date(week_start))
    
    if (count_col %in% names(df)) {
      max_week <- max(df$week_start, na.rm = TRUE)
      df %>%
        mutate(.n_tested = as.numeric(.data[[count_col]])) %>%
        group_by(across(all_of(group_var))) %>%
        complete(week_start = seq(min(week_start, na.rm = TRUE), max_week, by = "week"),
                 fill = list(.n_tested = 0)) %>%
        arrange(week_start, .by_group = TRUE) %>%
        mutate(
          small_week     = is.na(.n_tested) | .n_tested < threshold,
          suppress_hover = small_week |
            lag(small_week,  default = FALSE) |
            lead(small_week, default = FALSE)
        ) %>%
        group_by(week_start) %>%
        mutate(
          small_week     = any(small_week),
          suppress_hover = any(suppress_hover)
        ) %>%
        ungroup() %>%
        select(-.n_tested)
    } else {
      df %>%
        left_join(vigicasa_inc %>% dplyr::select(week_start, small_week, suppress_hover),
                  by = "week_start") %>%
        mutate(small_week     = coalesce(small_week, TRUE),
               suppress_hover = coalesce(suppress_hover, TRUE))
    }
  }
  
  age_group_map <- c(
    "0-4"  = "0-4",
    "5-24" = "5-24",
    "25+"  = "25+"
  )
  
  week_rows  <- function(df) if ("period" %in% names(df)) dplyr::filter(df, period == "week")  else df
  month_rows <- function(df) if ("period" %in% names(df)) dplyr::filter(df, period == "month") else df[0, ]
  
  monthly_rows <- function(df, group_var) {
    out <- month_rows(df)
    
    # Accept month_start as an alias (as in the VIGIFINCA files)
    if (!"month" %in% names(out) && "month_start" %in% names(out)) {
      out <- dplyr::rename(out, month = month_start)
    }
    
    # No month column at all: return an empty frame so the plots show "not yet available"
    if (!"month" %in% names(out)) {
      warning("monthly_rows(): no 'month' column found; returning empty data.")
      out <- out[0, , drop = FALSE]
      out$month <- as.Date(character())
      return(out)
    }
    
    out %>%
      filter(!is.na(.data[[group_var]])) %>%
      mutate(month = as.Date(.data$month))
  }
  vigicasa_deng_monthly <- vigicasa_inc_month
  
  age_monthly       <- monthly_rows(resp_incidence_age,       "age_grp")
  deng_muni_monthly <- monthly_rows(resp_incidence_municipio, "municipio_recent")
  deng_sex_monthly  <- monthly_rows(resp_incidence_sex,       "sex")
  
  resp_incidence_municipio <- week_rows(resp_incidence_municipio) %>%
    filter(!is.na(municipio_recent)) %>%
    add_strata_suppression("municipio_recent")
  
  resp_incidence_sex <- add_strata_suppression(week_rows(resp_incidence_sex), "sex")
  
  filtered_tab5b <- reactive({
    vigicasa_inc %>%
      dplyr::filter(
        week_start >= as.Date(input$date_range_tab5b[1]),
        week_start <= as.Date(input$date_range_tab5b[2])
      ) %>%
      mutate(week_start_chr = as.character(week_start))
  })
  
  
  # Positivity bar chart (tab5b) ----------------------------------------------
  output$positivity_plot_tab5b <- renderPlotly({
    es    <- input$language_tab5b == "es"
    p_key <- input$pathogen_tab5b
    d     <- filtered_tab5b()
    color <- pathogen_color[[p_key]]
    label <- pathogen_label(p_key, es)
    
    if (p_key %in% c("deng", "ali")) {
      d_m <- vigicasa_deng_monthly %>%
        filter(
          month >= floor_date(as.Date(input$date_range_tab5b[1]), "month"),
          month <= as.Date(input$date_range_tab5b[2])
        ) %>%
        mutate(month_chr = format(month, "%m/%Y"))
      
      if (nrow(d_m) == 0) {
        return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
      }
      
      d_m$pos_count         <- casa_pos_count(d_m, p_key)
      d_m$total_tested_path <- casa_tested_count(d_m, p_key)
      
      d_m <- d_m %>%
        mutate(
          pct_pos = ifelse(total_tested_path > 0, round(100 * pos_count / total_tested_path, 1), NA),
          hover_tested = paste0(
            "<b>", if (es) "Mes:" else "Month:", "</b> ", month_chr, "<br>",
            "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested_path, "<br>",
            "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
            "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
          ),
          hover_pos = paste0(
            "<b>", if (es) "Mes:" else "Month:", "</b> ", month_chr, "<br>",
            "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
            "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested_path, "<br>",
            "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
          ),
          hover_tested = if_else(small_month_deng,
                                 suppressed_hover_month(if (es) "Total Muestreados" else "Total Tested", month_chr, es),
                                 hover_tested),
          hover_pos    = if_else(small_month_deng,
                                 suppressed_hover_month(label, month_chr, es),
                                 hover_pos),
          total_tested_path = if_else(small_month_deng, NA_real_, as.numeric(total_tested_path)),
          pos_count         = if_else(small_month_deng, NA_real_, as.numeric(pos_count))
        )
      
      return(
        plot_ly(d_m, x = ~month) %>%
          add_bars(
            y            = ~total_tested_path,
            name         = if (es) "Total Muestreados" else "Total Tested",
            marker       = list(color = "grey", opacity = 0.4),
            text         = ~hover_tested,
            hoverinfo    = "text",
            textposition = "none"
          ) %>%
          add_bars(
            y            = ~pos_count,
            name         = if (es) paste("Positivos —", label) else paste("Positive —", label),
            marker       = list(color = color),
            text         = ~hover_pos,
            hoverinfo    = "text",
            textposition = "none"
          ) %>%
          layout(
            barmode       = "overlay",
            xaxis         = month_xaxis(es),
            yaxis         = list(title = if (es) "# Muestreados (mes)" else "# Tested (month)"),
            legend        = list(orientation = "h", x = 0, y = -0.25),
            hovermode     = "closest",
            margin        = list(b = 80),
            plot_bgcolor  = "white",
            paper_bgcolor = "white"
          )
      )
    }
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    is_arbo <- p_key %in% c("deng", "ali")
    
    d$pos_count         <- casa_pos_count(d, p_key)
    # Dengue and ALI are tested/counted via a different sample/denominator than the respiratory panel
    d$total_tested_path <- casa_tested_count(d, p_key)
    
    d <- d %>%
      mutate(
        hide_week = if (is_arbo) small_week_deng else small_week,
        pct_pos   = ifelse(total_tested_path > 0, round(100 * pos_count / total_tested_path, 1), NA),
        hover_tested = paste0(
          "<b>", if (es) "Semana:" else "Week:", "</b> ", week_start_chr, "<br>",
          "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested_path, "<br>",
          "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
          "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
        ),
        hover_pos = paste0(
          "<b>", if (es) "Semana:" else "Week:", "</b> ", week_start_chr, "<br>",
          "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
          "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested_path, "<br>",
          "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
        )
      ) %>%
      mutate(
        hover_tested      = if_else(hide_week,
                                    gihsn_suppressed_hover(if (es) "Total Muestreados" else "Total Tested",
                                                           week_start_chr, es),
                                    hover_tested),
        hover_pos         = if_else(hide_week,
                                    gihsn_suppressed_hover(label, week_start_chr, es),
                                    hover_pos),
        total_tested_path = if_else(hide_week, NA_real_, total_tested_path),
        pos_count         = if_else(hide_week, NA_real_, pos_count)
      )
    
    plot_ly(d, x = ~week_start) %>%
      add_bars(
        y            = ~total_tested_path,
        name         = if (es) "Total Muestreados" else "Total Tested",
        marker       = list(color = "grey", opacity = 0.4),
        text         = ~hover_tested,
        hoverinfo    = "text",
        textposition = "none"
      ) %>%
      add_bars(
        y            = ~pos_count,
        name         = if (es) paste("Positivos —", label) else paste("Positive —", label),
        marker       = list(color = color),
        text         = ~hover_pos,
        hoverinfo    = "text",
        textposition = "none"
      ) %>%
      layout(
        barmode       = "overlay",
        xaxis         = week_xaxis(es),
        yaxis         = list(title = if (es) "# Muestreados" else "# Tested"),
        legend        = list(orientation = "h", x = 0, y = -0.25),
        hovermode     = "closest",
        margin        = list(b = 80),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  # Incidence line chart (tab5b) — rolling solid + weekly dashed --------------
  
  casa_footnote <- function(es) {
    if (isTRUE(es)) {
      paste0("Notas:<br>",
             "1. Los datos se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana de datos<br>",
             "más reciente (promedio móvil de 2 semanas).<br>",
             "2. El denominador antes del 11-01-2026 es estimado (250); las semanas anteriores a esta fecha corresponden al<br>",
             "período previo al uso del formulario de vigilancia.<br>",
             "3. Dengue y ALI se presentan por mes (casos por 1,000 personas vigiladas en el mes).")
    } else {
      paste0("Notes:<br>",
             "1. Data are displayed as 3-week centered rolling averages with the exception of the most recent week of data<br>",
             "(2-week rolling average).<br>",
             "2. The denominator prior to 01-11-2026 is estimated (250); weeks before this date correspond to the period<br>",
             "before the surveillance form was in use.<br>",
             "3. Dengue and ALI are shown by month (cases per 1,000 people surveilled during the month).")
    }
  }
  
  casa_footnote_symp <- function(es) {
    if (isTRUE(es)) {
      paste0("Notas:<br>",
             "1. Los datos se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana de datos<br>",
             "más reciente (promedio móvil de 2 semanas).<br>",
             "2. El denominador antes del 11-01-2026 es estimado (250); las semanas anteriores a esta fecha corresponden al<br>",
             "período previo al uso del formulario de vigilancia.")
    } else {
      paste0("Notes:<br>",
             "1. Data are displayed as 3-week centered rolling averages with the exception of the most recent week of data<br>",
             "(2-week rolling average).<br>",
             "2. The denominator prior to 01-11-2026 is estimated (250); weeks before this date correspond to the period<br>",
             "before the surveillance form was in use.")
    }
  }
  
  casa_footnote_monthly <- function(es, group = NULL) {
    if (isTRUE(es)) {
      paste0("Notas:<br>1. La incidencia mensual es el número de casos por 1,000 personas vigiladas en el mes; los conteos son totales mensuales.",
             if (is.null(group)) "<br>2. El denominador antes del 11-01-2026 es estimado (250); los meses anteriores a esta fecha corresponden al<br>período previo al uso del formulario de vigilancia." else "")
    } else {
      paste0("Notes:<br>1. Monthly incidence is cases per 1,000 people surveilled during the month; counts are monthly totals.",
             if (is.null(group)) "<br>2. The denominator prior to 01-11-2026 is estimated (250); months before this date correspond to the period<br>before the surveillance form was in use." else "")
    }
  }
  
  monthly_yaxis <- function(es) {
    list(title = if (es) "Casos por 1,000 personas por mes" else "Cases per 1,000 people per month")
  }
  
  output$incidence_plot_tab5b <- renderPlotly({
    es       <- input$language_tab5b == "es"
    p_key    <- input$pathogen_tab5b
    d        <- filtered_tab5b()
    color    <- pathogen_color[[p_key]]
    label    <- pathogen_label(p_key, es)
    col_roll <- pathogen_inc_roll_col(p_key)
    col_raw  <- pathogen_inc_col(p_key)
    is_arbo  <- p_key %in% c("deng", "ali")
    
    if (is_arbo) {
      d_m <- vigicasa_deng_monthly %>%
        filter(
          month >= floor_date(as.Date(input$date_range_tab5b[1]), "month"),
          month <= as.Date(input$date_range_tab5b[2])
        ) %>%
        mutate(
          inc_month = .data[[pathogen_inc_month_col(p_key)]],
          month_chr = format(month, "%m/%Y")
        )
      
      if (nrow(d_m) == 0) {
        return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
      }
      
      d_m$pos_n    <- casa_pos_count(d_m, p_key)
      d_m$tested_n <- casa_tested_count(d_m, p_key)
      
      d_m <- d_m %>%
        mutate(hover_text = paste0(
          "<b>", label, " — ", if (es) "mensual" else "monthly", "</b><br>",
          if (es) "Mes: " else "Month: ", month_chr, "<br>",
          if (es) "Incidencia (por 1,000 por mes): " else "Incidence (per 1,000 per month): ",
          round(inc_month, 2), "<br>",
          casa_count_lines(pos_n, tested_n, es),
          if (es) "Vigilados (mes): " else "Surveilled (month): ", surveilled_month
        )) %>%
        mutate(hover_text = if_else(small_month_deng,
                                    suppressed_hover_month(label, month_chr, es),
                                    hover_text))
      
      return(
        plot_ly(d_m, x = ~month) %>%
          add_trace(
            y         = ~inc_month,
            type      = "scatter",
            mode      = "lines+markers",
            name      = if (es) paste(label, "— mensual") else paste(label, "— monthly"),
            line      = list(color = color, width = 2, dash = "solid"),
            marker    = list(color = color, size = 6),
            text      = ~hover_text,
            hoverinfo = "text"
          ) %>%
          layout(
            xaxis         = month_xaxis(es),
            yaxis         = monthly_yaxis(es),
            annotations   = list(
              list(
                text      = casa_footnote_monthly(es),
                x         = 0,
                y         = -0.5,
                xref      = "paper",
                yref      = "paper",
                xanchor   = "left",
                yanchor   = "top",
                showarrow = FALSE,
                align     = "left",
                font      = list(size = 10, color = "gray")
              )
            ),
            legend        = list(orientation = "h", x = 0, y = -0.25),
            hovermode     = "closest",
            margin        = list(b = 260, t = 40, l = 60, r = 20),
            plot_bgcolor  = "white",
            paper_bgcolor = "white"
          )
      )
    }
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    if (is.null(col_roll) || !(col_roll %in% names(d))) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos aún no disponibles") else paste(label, "- data not yet available")))
    }
    
    has_raw <- !is.null(col_raw) && col_raw %in% names(d)
    
    d$pos_n    <- casa_pos_count(d, p_key)
    d$tested_n <- casa_tested_count(d, p_key)
    
    d <- d %>%
      mutate(
        hide_week   = small_week,
        hide_roll   = suppress_hover,
        count_lines = casa_count_lines(pos_n, tested_n, es),
        inc_roll    = .data[[col_roll]],
        hover_roll  = paste0(
          "<b>", label, " — ", if (es) "promedio móvil" else "rolling avg", "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_roll, 2), "<br>",
          count_lines,
          if (es) "Vigilados: " else "Surveilled: ", surveilled
        )
      ) %>%
      mutate(
        hover_roll = if_else(hide_roll,
                             gihsn_suppressed_hover(
                               paste0(label, " — ", if (es) "promedio móvil" else "rolling avg"),
                               week_start_chr, es),
                             hover_roll)
      )
    
    if (has_raw) {
      d <- d %>%
        mutate(
          inc_raw   = .data[[col_raw]],
          hover_raw = paste0(
            "<b>", label, " — ", if (es) "semanal" else "weekly", "</b><br>",
            if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
            if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_raw, 2), "<br>",
            count_lines,
            if (es) "Vigilados: " else "Surveilled: ", surveilled
          )
        ) %>%
        mutate(
          hover_raw = if_else(hide_week,
                              gihsn_suppressed_hover(
                                paste0(label, " — ", if (es) "semanal" else "weekly"),
                                week_start_chr, es),
                              hover_raw)
        )
    }
    
    p <- plot_ly(d, x = ~week_start) %>%
      add_trace(
        y         = ~inc_roll,
        type      = "scatter",
        mode      = "lines+markers",
        name      = if (es) paste(label, "— promedio móvil") else paste(label, "— rolling avg"),
        line      = list(color = color, width = 2, dash = "solid"),
        marker    = list(color = color, size = 5),
        text      = ~hover_roll,
        hoverinfo = "text"
      )
    
    if (has_raw) {
      p <- p %>%
        add_trace(
          y         = ~inc_raw,
          type      = "scatter",
          mode      = "lines+markers",
          name      = if (es) paste(label, "— semanal") else paste(label, "— weekly"),
          line      = list(color = color, width = 2, dash = "dash"),
          marker    = list(color = color, size = 5, symbol = "circle-open"),
          text      = ~hover_raw,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis         = week_xaxis(es),
        yaxis         = list(title = if (es) "Casos por 1,000 personas" else "Cases per 1,000 people"),
        annotations   = list(
          list(
            text      = casa_footnote(es),
            x         = 0,
            y         = -0.5,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.25),
        hovermode     = "closest",
        margin        = list(b = 260, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  age_colors <- c(
    "0-4"  = "#E41A1C",
    "5-24" = "#377EB8",
    "25+"  = "#4DAF4A"
  )
  
  output$age_incidence_plot_tab5b <- renderPlotly({
    es      <- input$language_tab5b == "es"
    p_key   <- input$pathogen_tab5b
    label   <- pathogen_label(p_key, es)
    is_arbo <- p_key %in% c("deng", "ali")
    col_raw <- pathogen_inc_month_col(p_key)
    src     <- age_monthly
    
    if (is.null(col_raw) || nrow(src) == 0 || !(col_raw %in% names(src))) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos por edad aún no disponibles") else paste(label, "- age-stratified data not yet available")))
    }
    
    d <- src %>%
      filter(
        month >= floor_date(as.Date(input$date_range_tab5b[1]), "month"),
        month <= as.Date(input$date_range_tab5b[2])
      ) %>%
      mutate(
        inc_month = .data[[col_raw]],
        month_chr = format(month, "%m/%Y"),
        hide      = if (is_arbo) small_month_deng else small_month
      )
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>%
               layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    d$pos_n    <- casa_pos_count(d, p_key)
    d$tested_n <- casa_tested_count(d, p_key)
    
    age_levels    <- unique(unname(age_group_map))
    extra_palette <- c("#E41A1C", "#377EB8", "#4DAF4A", "#FF7F00", "#984EA3", "#A65628")
    
    p <- plot_ly()
    
    for (i in seq_along(age_levels)) {
      ag    <- age_levels[i]
      d_ag  <- dplyr::filter(d, age_grp == ag)
      color <- if (ag %in% names(age_colors)) age_colors[[ag]] else extra_palette[(i - 1) %% length(extra_palette) + 1]
      
      if (nrow(d_ag) == 0) next
      
      d_ag <- d_ag %>%
        mutate(hover_text = paste0(
          "<b>", label, " | ", ag, " — ", if (es) "mensual" else "monthly", "</b><br>",
          if (es) "Mes: " else "Month: ", month_chr, "<br>",
          if (es) "Incidencia (por 1,000 por mes): " else "Incidence (per 1,000 per month): ",
          round(inc_month, 2), "<br>",
          casa_count_lines(pos_n, tested_n, es),
          if (es) "Vigilados (mes): " else "Surveilled (month): ", surveilled_month
        )) %>%
        mutate(hover_text = if_else(hide,
                                    suppressed_hover_month(paste0(label, " | ", ag), month_chr, es),
                                    hover_text))
      
      p <- p %>%
        add_trace(
          data        = d_ag,
          x           = ~month,
          y           = ~inc_month,
          type        = "scatter",
          mode        = "lines+markers",
          name        = ag,
          legendgroup = ag,
          line        = list(color = color, width = 2, dash = "solid"),
          marker      = list(color = color, size = 6),
          text        = ~hover_text,
          hoverinfo   = "text"
        )
    }
    
    p %>% layout(
      xaxis         = month_xaxis(es),
      yaxis         = monthly_yaxis(es),
      annotations   = list(
        list(
          text      = casa_footnote_monthly(es, "age"),
          x         = 0,
          y         = -0.6,
          xref      = "paper",
          yref      = "paper",
          xanchor   = "left",
          yanchor   = "top",
          showarrow = FALSE,
          align     = "left",
          font      = list(size = 10, color = "gray")
        )
      ),
      legend        = list(orientation = "h", x = 0, y = -0.3),
      hovermode     = "closest",
      margin        = list(b = 260, t = 40, l = 60, r = 20),
      plot_bgcolor  = "white",
      paper_bgcolor = "white"
    )
  })
  
  strata_incidence_plot <- function(es, p_key, group_var, weekly_src, monthly_src,
                                    level_label, level_colors, footnote_group, levels = NULL) {
    label   <- pathogen_label(p_key, es)
    is_arbo <- p_key %in% c("deng", "ali")
    
    src <- if (is_arbo) monthly_src else weekly_src
    col <- if (is_arbo) pathogen_inc_month_col(p_key) else pathogen_inc_roll_col(p_key)
    
    if (is.null(col) || nrow(src) == 0 || !(col %in% names(src))) {
      return(NULL)
    }
    
    d <- if (is_arbo) {
      src %>%
        filter(
          month >= floor_date(as.Date(input$date_range_tab5b[1]), "month"),
          month <= as.Date(input$date_range_tab5b[2])
        ) %>%
        mutate(x_date = month, time_chr = format(month, "%m/%Y"), hide = small_month_deng,
               surv_n = surveilled_month)
    } else {
      src %>%
        filter(
          week_start >= as.Date(input$date_range_tab5b[1]),
          week_start <= as.Date(input$date_range_tab5b[2])
        ) %>%
        mutate(x_date = week_start, time_chr = as.character(week_start), hide = suppress_hover,
               surv_n = surveilled)
    }
    d <- d %>% mutate(inc_plot = as.numeric(.data[[col]]))
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>%
               layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    d$pos_n    <- casa_pos_count(d, p_key)
    d$tested_n <- casa_tested_count(d, p_key)
    
    time_lbl <- if (is_arbo) { if (es) "Mes: " else "Month: " } else { if (es) "Semana: " else "Week: " }
    inc_lbl  <- if (is_arbo) { if (es) "Incidencia (por 1,000 por mes): " else "Incidence (per 1,000 per month): " }
    else         { if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): " }
    surv_lbl <- if (is_arbo) { if (es) "Vigilados (mes): " else "Surveilled (month): " }
    else         { if (es) "Vigilados: " else "Surveilled: " }
    
    lvls <- if (is.null(levels)) sort(unique(d[[group_var]])) else intersect(levels, unique(d[[group_var]]))
    
    p <- plot_ly()
    
    for (lv in lvls) {
      d_lv     <- d[d[[group_var]] == lv & !is.na(d[[group_var]]), ]
      color    <- level_colors(lv)
      lv_label <- level_label(lv)
      
      if (nrow(d_lv) == 0) next
      
      d_lv <- d_lv %>%
        mutate(hover_text = paste0(
          "<b>", label, " | ", lv_label, "</b><br>",
          time_lbl, time_chr, "<br>",
          inc_lbl, round(inc_plot, 2), "<br>",
          casa_count_lines(pos_n, tested_n, es),
          surv_lbl, round(as.numeric(surv_n))
        )) %>%
        mutate(hover_text = if_else(
          hide,
          if (is_arbo) suppressed_hover_month(paste0(label, " | ", lv_label), time_chr, es)
          else         gihsn_suppressed_hover(paste0(label, " | ", lv_label), time_chr, es),
          hover_text))
      
      p <- p %>%
        add_trace(
          data        = d_lv,
          x           = ~x_date,
          y           = ~inc_plot,
          type        = "scatter",
          mode        = "lines+markers",
          name        = lv_label,
          legendgroup = as.character(lv),
          line        = list(color = color, width = 2, dash = "solid"),
          marker      = list(color = color, size = if (is_arbo) 6 else 4),
          text        = ~hover_text,
          hoverinfo   = "text"
        )
    }
    
    p %>% layout(
      xaxis         = if (is_arbo) month_xaxis(es) else week_xaxis(es),
      yaxis         = if (is_arbo) monthly_yaxis(es) else list(title = if (es) "Casos por 1,000 personas" else "Cases per 1,000 people"),
      annotations   = list(
        list(
          text      = if (is_arbo) casa_footnote_monthly(es, footnote_group) else casa_footnote(es),
          x         = 0,
          y         = -0.6,
          xref      = "paper",
          yref      = "paper",
          xanchor   = "left",
          yanchor   = "top",
          showarrow = FALSE,
          align     = "left",
          font      = list(size = 10, color = "gray")
        )
      ),
      legend        = list(orientation = "h", x = 0, y = -0.3),
      hovermode     = "closest",
      margin        = list(b = 260, t = 40, l = 60, r = 20),
      plot_bgcolor  = "white",
      paper_bgcolor = "white"
    )
  }
  
  output$municipio_incidence_plot_tab5b <- renderPlotly({
    es    <- input$language_tab5b == "es"
    p_key <- input$pathogen_tab5b
    label <- pathogen_label(p_key, es)
    
    mun_levels  <- sort(unique(c(as.character(resp_incidence_municipio$municipio_recent),
                                 as.character(deng_muni_monthly$municipio_recent))))
    mun_palette <- setNames(
      rep_len(c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02"),
              length(mun_levels)),
      mun_levels
    )
    
    p <- strata_incidence_plot(
      es, p_key, "municipio_recent",
      weekly_src     = resp_incidence_municipio,
      monthly_src    = deng_muni_monthly,
      level_label    = municipio_label,
      level_colors   = function(lv) mun_palette[[as.character(lv)]],
      footnote_group = "muni"
    )
    
    if (is.null(p)) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos por municipio aún no disponibles") else paste(label, "- municipality-stratified data not yet available")))
    }
    p
    
  })  # closes municipio_incidence_plot_tab5b
  
  # --- Sex stratification -----------------------------------------------------
  
  sex_label <- function(code, es) {
    code_chr <- as.character(code)
    lbl_map  <- c(
      "Male"   = if (es) "Masculino" else "Male",
      "Female" = if (es) "Femenino"  else "Female"
    )
    if (!is.na(code_chr) && code_chr %in% names(lbl_map)) lbl_map[[code_chr]] else code_chr   # fall back to raw code if not mapped
  }
  
  sex_colors <- c(
    "Male"   = "#1F78B4",
    "Female" = "#E7298A"
  )
  
  output$sex_incidence_plot_tab5b <- renderPlotly({
    es    <- input$language_tab5b == "es"
    p_key <- input$pathogen_tab5b
    label <- pathogen_label(p_key, es)
    
    p <- strata_incidence_plot(
      es, p_key, "sex",
      weekly_src     = resp_incidence_sex,
      monthly_src    = deng_sex_monthly,
      level_label    = function(lv) sex_label(lv, es),
      level_colors   = function(lv) if (lv %in% names(sex_colors)) sex_colors[[lv]] else "#7F7F7F",
      footnote_group = "sex"
    )
    
    if (is.null(p)) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos por sexo aún no disponibles") else paste(label, "- sex-stratified data not yet available")))
    }
    p
  })
  
  
  # --------------------------------------------------------------------------
  #                             VIGIFINCA
  # --------------------------------------------------------------------------
  
  output$info_VFinca_text <- renderUI({
    markdown(if (input$language_VFinca == "es") Info_VFinca else Info_VFinca_eng)
  })
  
  output$finca_note_tab6 <- renderUI({
    make_note(if (input$language_VFinca == "es") finca_note else finca_note_eng)
  })
  
  output$finca_note_tab6b <- renderUI({
    make_note(if (input$language_tab6b == "es") finca_note else finca_note_eng)
  })
  
  output$info_VFinca_defs <- renderUI({
    es <- input$language_VFinca == "es"
    tagList(
      tags$style(HTML("
      .small-defs, .small-defs p, .small-defs li, .small-defs strong {
        font-size: 12px !important;
      }
    ")),
      div(class = "small-defs",
          markdown(if (es) Info_VFinca_defs else Info_VFinca_defs_eng))
    )
  })
  
  # ---- VigiFinca plot titles -------------------------------------------------
  output$finca_inc_plot_header <- renderUI({
    h3(if (input$language_VFinca == "es")
      "VigiFinca - Incidencia de Patógenos (Promedio móvil de 3 semanas; Dengue y ALI mensual)"
      else
        "VigiFinca - Pathogen Incidence (3-week Rolling Average; Dengue and ALI Monthly)")
  })
  
  output$finca_resp_stacked_plot_header <- renderUI({
    h3(if (input$language_VFinca == "es") "VigiFinca - Desglose Semanal de Muestreo Respiratorio" else "VigiFinca - Weekly Respiratory Testing Breakdown")
  })
  
  output$finca_deng_stacked_plot_header <- renderUI({
    h3(if (input$language_VFinca == "es") "VigiFinca - Desglose Mensual de Muestreo de Dengue" else "VigiFinca - Monthly Dengue Testing Breakdown")
  })
  
  output$finca_symptom_resp_plot_header <- renderUI({
    h3(if (input$language_VFinca == "es") "VigiFinca - Incidencia de Síntomas Respiratorios (Promedio móvil de 3 semanas)" else "VigiFinca - Respiratory Symptom Incidence (3-week Rolling Average)")
  })
  
  output$finca_symptom_deng_plot_header <- renderUI({
    h3(if (input$language_VFinca == "es") "VigiFinca - Incidencia de Síntomas de Dengue (Mensual)" else "VigiFinca - Dengue Symptom Incidence (Monthly)")
  })
  
  # ---- VigiFinca footnotes ---------------------------------------------------
  finca_footnote <- function(es) {
    txt <- if (isTRUE(es)) {
      "Notas:
      1. Los datos se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana de datos
      más reciente (promedio móvil de 2 semanas).
      2. Los denominadores son estimados según el tamaño de la fuerza laboral estacional de las fincas."
    } else {
      "Notes:
      1. Data are displayed as 3-week centered rolling averages with the exception of the most recent week of data
      (2-week rolling average).
      2. Denominators are estimated based on seasonal farm workforce sizes."
    }
    gsub("\\s*\n\\s*", "<br>", txt)
  }
  
  finca_footnote_co <- function(es) {
    if (isTRUE(es)) {
      "Notas: Se define como coinfección a todo paciente con resultado positivo para al menos 2 de los patógenos para los que fue analizado."
    } else {
      "Notes: Coinfection is defined as any patient who tested positive for at least 2 of the pathogens for which they were tested."
    }
  }
  
  finca_footnote_monthly <- function(es) {
    if (isTRUE(es)) {
      "Notas:<br>1. Los datos de dengue se presentan por mes de toma de muestra: los conteos son totales mensuales y la incidencia es por 1,000 personas-mes.<br>2. Los denominadores son estimados según el tamaño de la fuerza laboral estacional de las fincas."
    } else {
      "Notes:<br>1. Dengue data are shown by month of sample collection: counts are monthly totals and incidence is per 1,000 person-months.<br>2. Denominators are estimated based on seasonal farm workforce sizes."
    }
  }
  
  
  finca_footnote_symptoms <- function(es) {
    if (isTRUE(es)) {
      paste0("Notas:<br>",
             "1. Los datos se presentan como promedios móviles centrados de 3 semanas, con excepción de la semana de datos<br>",
             "más reciente (promedio móvil de 2 semanas).<br>",
             "2. Los denominadores son estimados según el tamaño de la fuerza laboral estacional de las fincas.<br>",
             "3. ILI (enfermedad tipo influenza): requiere fiebre (≥38 °C) más tos y/o dolor de garganta.")
    } else {
      paste0("Notes:<br>",
             "1. Data are displayed as 3-week centered rolling averages with the exception of the most recent week of data<br>",
             "(2-week rolling average).<br>",
             "2. Denominators are estimated based on seasonal farm workforce sizes.<br>",
             "3. ILI (influenza-like illness): requires fever (≥38°C) plus cough and/or sore throat.")
    }
  }
  
  
  finca_threshold <- 5
  
  add_finca_suppression <- function(df, threshold = finca_threshold) {
    df <- df %>%
      mutate(week_start   = as.Date(week_start),
             total_tested = as.numeric(total_tested))
    
    max_week <- max(df$week_start, na.rm = TRUE)
    
    df %>%
      group_by(lugar, source) %>%
      complete(week_start = seq(min(week_start, na.rm = TRUE), max_week, by = "week"),
               fill = list(total_tested = 0)) %>%
      arrange(week_start, .by_group = TRUE) %>%
      mutate(
        small_week_own     = is.na(total_tested) | total_tested < threshold,
        suppress_hover_own = small_week_own |
          lag(small_week_own,  default = FALSE) |
          lead(small_week_own, default = FALSE)
      ) %>%
      group_by(source, week_start) %>%
      mutate(
        # TRUE if either farm (not Overall) is small this week
        site_small       = any(small_week_own[lugar != "Overall"]),
        site_suppress    = any(suppress_hover_own[lugar != "Overall"]),
        # Overall: judged on its own count only
        # Farms: both suppressed if either farm is small
        small_week     = if_else(lugar == "Overall", small_week_own,     site_small),
        suppress_hover = if_else(lugar == "Overall", suppress_hover_own, site_suppress)
      ) %>%
      ungroup() %>%
      select(-site_small, -site_suppress)
  }
  
  finca_monthly <- vigifinca_results_roll %>%
    filter(period == "month") %>%
    mutate(
      month_start     = as.Date(month_start),
      total_tested    = as.numeric(total_tested),
      small_month_own = is.na(total_tested) | total_tested < finca_threshold
    ) %>%
    group_by(source, month_start) %>%
    mutate(
      # Overall: judged on its own count only
      # Farms: both suppressed if either farm is small
      site_small  = any(small_month_own[lugar != "Overall"]),
      small_month = if_else(lugar == "Overall", small_month_own, site_small)
    ) %>%
    ungroup() %>%
    select(-site_small) %>%
    mutate(month_chr = format(month_start, "%m/%Y"))
  
  
  # Weekly data is respiratory only; dengue is shown monthly (finca_monthly)
  vigifinca_results_roll <- vigifinca_results_roll %>%
    filter(period == "week", source == "Resp") %>%
    add_finca_suppression()
  

  
  finca_symptoms_deng_monthly <- vigifinca_symptoms_deng %>%
    filter(period == "month") %>%
    mutate(month_start = as.Date(month_start)) %>%
    left_join(
      finca_monthly %>%
        filter(source == "Deng") %>%
        dplyr::select(lugar, month_start, small_month),
      by = c("lugar", "month_start")
    ) %>%
    mutate(
      small_month = coalesce(small_month, TRUE),
      month_chr   = format(month_start, "%m/%Y")
    )
  
  finca_month_view <- function(p_key, start, end, lugares = NULL) {
    d <- finca_monthly %>%
      filter(
        source      == "Deng",
        month_start >= floor_date(as.Date(start), "month"),
        month_start <= as.Date(end)
      )
    if (!is.null(lugares)) d <- d %>% filter(lugar %in% lugares)
    d %>%
      mutate(
        pos_n    = if (p_key == "deng") igm_pos else total_tested,
        tested_n = total_tested,
        inc      = 1000 * (if (p_key == "deng") igm_pos_inc_month else tested_inc_month)
      )
  }
  
  finca_flags <- function(src) {
    vigifinca_results_roll %>%
      filter(source == src) %>%
      dplyr::select(lugar, week_start, small_week, suppress_hover)
  }
  
  finca_get_num <- function(d, col) {
    if (!is.null(col) && col %in% names(d)) as.numeric(d[[col]]) else rep(NA_real_, nrow(d))
  }
  
  finca_count_lines <- function(pos, tested, es, roll = FALSE) {
    sfx <- if (roll) (if (es) " (3 sem)" else " (3-wk)") else ""
    paste0(
      ifelse(is.na(pos), "",
             paste0(if (es) "Pruebas Positivas" else "Positive Tests", sfx, ": ", pos, "<br>")),
      ifelse(is.na(tested), "",
             paste0(if (es) "Muestreados" else "Tested", sfx, ": ", tested, "<br>"))
    )
  }
  
  # ---- VigiFinca Cards ------------------------------------------------------
  selected_week_data_finca <- reactive({
    d <- vigifinca_results_roll %>%
      dplyr::filter(
        lugar      == input$lugar_tab6,
        source     == "Resp",
        week_start >= as.Date(input$date_range_input_tab6[1]),
        week_start <= as.Date(input$date_range_input_tab6[2])
      )
    req(nrow(d) > 0)
    d %>% dplyr::filter(week_start == max(week_start))
  })
  
  output$finca_cards_week <- renderUI({
    d  <- selected_week_data_finca()
    req(nrow(d) > 0)
    es <- input$language_VFinca == "es"
    
    wk <- as.Date(d$week_start)
    date_txt <- if (es) format(wk, "%d/%m/%Y") else format(wk, "%m/%d/%Y")
    
    h4(
      paste0(if (es) "Semana del " else "Week of ", date_txt),
      style = "color: #666; margin-bottom: 10px;"
    )
  })
  
  output$finca_card_tested <- renderUI({
    d  <- selected_week_data_finca()
    req(nrow(d) > 0)
    es <- input$language_VFinca == "es"
    make_card(
      title    = if (es) "Participantes analizados" else "Tested Participants",
      value    = if (isTRUE(d$small_week)) "<5" else scales::comma(d$total_tested),
      subtitle = if (isTRUE(d$small_week)) (if (es) "Datos suprimidos" else "Data suppressed"),
      color    = "#F77F00"
    )
  })
  
  output$finca_card_top_pathogen <- renderUI({
    d  <- selected_week_data_finca()
    req(nrow(d) > 0)
    es <- input$language_VFinca == "es"
    
    if (isTRUE(d$small_week)) {
      return(make_card(
        title    = if (es) "Patógeno Más Común" else "Most Common Pathogen",
        value    = if (es) "Suprimido" else "Suppressed",
        subtitle = if (es) "Menos de 5 personas analizadas" else "Fewer than 5 people tested",
        color    = "#D7191C"
      ))
    }
    
    pathogen_counts <- c(
      "Influenza A" = d$inf_a_pos,
      "Influenza B" = d$inf_b_pos,
      "SARS-CoV-2"  = d$scv2_pos,
      "RSV"         = d$vsr_pos
    )
    top_name  <- names(which.max(pathogen_counts))
    top_count <- max(pathogen_counts, na.rm = TRUE)
    
    make_card(
      title    = if (es) "Patógeno Más Común" else "Most Common Pathogen",
      value    = top_name,
      subtitle = paste0(top_count, if (es) " casos positivos" else " positive cases"),
      color    = "#D7191C"
    )
  })
  
  # ---- Tab 6a: Incidence plot (rolling, all pathogens together) ------------
  output$inc_plot_tab6 <- renderPlotly({
    es    <- input$language_VFinca == "es"
    start <- input$date_range_input_tab6[1]
    end   <- input$date_range_input_tab6[2]
    
    resp_data <- vigifinca_results_roll %>%
      filter(
        lugar      == input$lugar_tab6,
        source     == "Resp",
        week_start >= as.Date(start),
        week_start <= as.Date(end)
      ) %>%
        mutate(
          flu_gen_pos      = inf_a_pos + inf_b_pos,
          flu_gen_pos_roll = inf_a_pos_roll + inf_b_pos_roll,
          flu_gen_inc_roll = flu_gen_pos_roll / denom_roll,
          ari_inc_roll     = tested_inc_roll
      )
    
    deng_m <- bind_rows(
      finca_month_view("deng", start, end, input$lugar_tab6) %>% mutate(pathogen = "igm_pos_inc_roll"),
      finca_month_view("ali",  start, end, input$lugar_tab6) %>% mutate(pathogen = "ali_inc_roll")
    )
    
    if (nrow(resp_data) == 0 && nrow(deng_m) == 0) {
      return(plotly_empty() %>%
               layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    color_map <- c(
      "flu_gen_inc_roll"   = "#E41A1C",
      "inf_a_pos_inc_roll" = "#FF7F00",
      "inf_b_pos_inc_roll" = "#984EA3",
      "vsr_pos_inc_roll"   = "#4DAF4A",
      "scv2_pos_inc_roll"  = "#377EB8",
      "igm_pos_inc_roll"   = "#F781BF",
      "ari_inc_roll"       = "#A65628",
      "ali_inc_roll"       = "#999999"
    )
    
    label_map <- c(
      "flu_gen_inc_roll"   = "Influenza (General)",
      "inf_a_pos_inc_roll" = "Influenza A",
      "inf_b_pos_inc_roll" = "Influenza B",
      "scv2_pos_inc_roll"  = "SARS-CoV-2",
      "vsr_pos_inc_roll"   = "RSV",
      "igm_pos_inc_roll"   = if (es) "Dengue (mensual)" else "Dengue (monthly)",
      "ari_inc_roll"       = "ARI",
      "ali_inc_roll"       = if (es) "ALI (mensual)" else "ALI (monthly)"
    )
    
    resp_plot <- resp_data %>%
      select(week_start, total_tested, denom, suppress_hover,
             flu_gen_inc_roll, inf_a_pos_inc_roll, inf_b_pos_inc_roll, vsr_pos_inc_roll, scv2_pos_inc_roll, ari_inc_roll,
             flu_gen_pos, inf_a_pos, inf_b_pos, vsr_pos, scv2_pos) %>%
      pivot_longer(
        cols      = c(flu_gen_inc_roll, inf_a_pos_inc_roll, inf_b_pos_inc_roll, vsr_pos_inc_roll, scv2_pos_inc_roll, ari_inc_roll),
        names_to  = "pathogen",
        values_to = "inc_value"
      ) %>%
      mutate(
        pos_count = case_when(
          pathogen == "flu_gen_inc_roll"   ~ as.numeric(flu_gen_pos),
          pathogen == "inf_a_pos_inc_roll" ~ as.numeric(inf_a_pos),
          pathogen == "inf_b_pos_inc_roll" ~ as.numeric(inf_b_pos),
          pathogen == "scv2_pos_inc_roll"  ~ as.numeric(scv2_pos),
          pathogen == "vsr_pos_inc_roll"   ~ as.numeric(vsr_pos),
          pathogen == "ari_inc_roll"       ~ as.numeric(total_tested),
          TRUE ~ NA_real_
        ),
        pathogen_label  = unname(label_map[pathogen]),
        inc_value_per1k = coalesce(inc_value, 0) * 1000,
        week_start_chr  = as.character(week_start),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000; promedio móvil 3 sem): " else "Incidence (per 1,000; 3-wk rolling avg): ",
          round(inc_value_per1k, 2), "<br>",
          if (es) "Pruebas Positivas (semana): " else "Positive Tests (week): ", pos_count, "<br>",
          if (es) "Muestreados (semana): " else "Tested (week): ", total_tested, "<br>",
          if (es) "Denominador Poblacional (semana): " else "Population Denom (week): ", denom
        ),
        hover_text = if_else(suppress_hover,
                             gihsn_suppressed_hover(pathogen_label, week_start_chr, es),
                             hover_text)
      ) %>%
      select(week_start, pathogen, inc_value_per1k, hover_text)
   
    deng_plot <- deng_m %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Mes: " else "Month: ", month_chr, "<br>",
          if (es) "Incidencia (por 1,000 personas-mes): " else "Incidence (per 1,000 person-months): ", round(inc, 2), "<br>",
          if (es) "Pruebas Positivas (mes): " else "Positive Tests (month): ", pos_n, "<br>",
          if (es) "Muestreados (mes): " else "Tested (month): ", tested_n, "<br>",
          if (es) "Denominador Poblacional: " else "Population Denom: ", person_months
        ),
        hover_text = if_else(small_month,
                             suppressed_hover_month(pathogen_label, month_chr, es),
                             hover_text)
      ) %>%
      transmute(week_start = month_start, pathogen, inc_value_per1k = inc, hover_text)
   
    
    plot_data <- bind_rows(resp_plot, deng_plot)
    
    
    p <- plot_ly()
    
    pathogens_to_plot <- c("ari_inc_roll", "ali_inc_roll", "flu_gen_inc_roll", "inf_a_pos_inc_roll", "inf_b_pos_inc_roll",
                           "scv2_pos_inc_roll", "vsr_pos_inc_roll", "igm_pos_inc_roll")
    
    # ARI and ALI on right axis
    y2_paths <- c("ari_inc_roll", "ali_inc_roll")
    
    for (path in pathogens_to_plot) {
      df_path    <- plot_data %>% dplyr::filter(pathogen == path)
      line_style <- if (path %in% c("ari_inc_roll", "ali_inc_roll")) "dash" else "solid"
      if (nrow(df_path) == 0) next
      
      p <- p %>%
        add_trace(
          data      = df_path,
          x         = ~week_start,
          y         = ~inc_value_per1k,
          type      = "scatter",
          mode      = "lines+markers",
          name      = label_map[[path]],
          yaxis     = if (path %in% y2_paths) "y2" else "y",
          line      = list(color = color_map[[path]], width = 2, dash = line_style),
          marker    = list(color = color_map[[path]], size = 5),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          dtick      = "M1",
          tickangle  = -45,
          tickformat = "%b %Y",
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title     = if (es) "Incidencia (por 1,000 Personas)" else "Incidence (per 1,000 People)",
          rangemode = "tozero"
        ),
        yaxis2 = list(
          title      = if (es) "ARI / ALI (muestreados) por 1,000 Personas" else "ARI / ALI (tested) per 1,000 People",
          overlaying = "y",
          side       = "right",
          showgrid   = FALSE,
          rangemode  = "tozero",
          titlefont  = list(color = "#555555"),
          tickfont   = list(color = "#555555")
        ),
        annotations = list(
          list(
            text      = paste0(finca_footnote(es), "<br>",
                               if (es) "3. Dengue y ALI se muestran por mes (por 1,000 personas-mes)."
                               else "3. Dengue and ALI are shown by month (per 1,000 person-months)."),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -150,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend = list(
          orientation = "h", x = 0, y = -0.3,
          xanchor = "left", yanchor = "top", font = list(size = 11)
        ),
        hovermode     = "closest",
        margin        = list(b = 260, t = 40, l = 60, r = 70),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  # closes inc_plot_tab6

  # ---- Tab 6b: Respiratory stacked bar (% of tested) ------------------------
  output$resp_stacked_plot_tab6 <- renderPlotly({
    es <- input$language_VFinca == "es"
    
    filtered_data <- vigifinca_results_roll %>%
      filter(
        lugar      == input$lugar_tab6,
        source     == "Resp",
        week_start >= as.Date(input$date_range_input_tab6[1]),
        week_start <= as.Date(input$date_range_input_tab6[2])
      ) %>%
      mutate(
        across(c(inf_a_pos_co, inf_b_pos_co, sars_cov2_pos_co, vsr_pos_co, conif), ~ coalesce(as.numeric(.x), 0)),
        neg_all = pmax(total_tested - (inf_a_pos_co + inf_b_pos_co + sars_cov2_pos_co + vsr_pos_co + conif), 0)
      )
    
    if (nrow(filtered_data) == 0) {
      return(plotly_empty() %>%
               layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    color_map <- c(
      "inf_a_pos_co"     = "#FF7F00",
      "inf_b_pos_co"     = "#984EA3",
      "sars_cov2_pos_co" = "#377EB8",
      "vsr_pos_co"       = "#4DAF4A",
      "conif"            = "#652A0E",
      "neg_all"          = "#BDBDBD"
    )
    
    label_map <- if (es) {
      c("inf_a_pos_co" = "Influenza A", "inf_b_pos_co" = "Influenza B",
        "sars_cov2_pos_co" = "SARS-CoV-2", "vsr_pos_co" = "RSV",
        "conif" = "Coinfección", "neg_all" = "Negativo para Todos")
    } else {
      c("inf_a_pos_co" = "Influenza A", "inf_b_pos_co" = "Influenza B",
        "sars_cov2_pos_co" = "SARS-CoV-2", "vsr_pos_co" = "RSV",
        "conif" = "Coinfection", "neg_all" = "Negative for All")
    }
    
    pathogens <- c("inf_a_pos_co", "inf_b_pos_co", "sars_cov2_pos_co", "vsr_pos_co", "conif", "neg_all")
    
    

    plot_data <- filtered_data %>%
      select(week_start, total_tested, small_week, all_of(pathogens)) %>%
      pivot_longer(cols = all_of(pathogens), names_to = "pathogen", values_to = "count") %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        pct            = ifelse(total_tested > 0, count / total_tested * 100, 0),
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Cantidad: " else "Count: ", count, "<br>",
          if (es) "% de Muestreados: " else "% of Tested: ", round(pct, 1), "%<br>",
          if (es) "Total Muestreados: " else "Total Tested: ", total_tested
        ),
        hover_text = if_else(small_week,
                             gihsn_suppressed_hover(pathogen_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (path in pathogens) {
      df_path <- plot_data %>% dplyr::filter(pathogen == path)
      p <- p %>%
        add_trace(
          data         = df_path,
          x            = ~week_start,
          y            = ~pct,
          type         = "bar",
          name         = label_map[[path]],
          marker       = list(color = color_map[[path]]),
          text         = ~hover_text,
          hoverinfo    = "text",
          textposition = "none"
        )
    }
    
    p %>%
      layout(
        barmode = "stack",
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          dtick      = "M1",
          tickangle  = -45,
          tickformat = "%b %Y",
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title      = if (es) "% de Personas Muestreadas" else "% of People Tested",
          range      = c(0, 100),
          ticksuffix = "%"
        ),
        annotations = list(
          list(
            text      = finca_footnote_co(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -170,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.4),
        hovermode     = "closest",
        margin        = list(b = 240, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  # closes resp_stacked_plot_tab6
  
  # ---- Tab 6b: Dengue stacked bar (% of tested, IgM+ vs negative) -----------
  output$deng_stacked_plot_tab6 <- renderPlotly({
    es <- input$language_VFinca == "es"
    
    d <- finca_month_view("deng", input$date_range_input_tab6[1], input$date_range_input_tab6[2],
                          input$lugar_tab6) %>%
      mutate(neg_all = pmax(total_tested - igm_pos, 0))
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>%
               layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    color_map <- c("igm_pos" = "#E41A1C", "neg_all" = "#BDBDBD")
    
    label_map <- if (es) {
      c("igm_pos" = "Dengue Positivo", "neg_all" = "Negativo")
    } else {
      c("igm_pos" = "Dengue Positive", "neg_all" = "Negative")
    }
    
    pathogens <- c("igm_pos", "neg_all")
    
    plot_data <- d %>%
      select(month_start, month_chr, total_tested, small_month, all_of(pathogens)) %>%
      pivot_longer(cols = all_of(pathogens), names_to = "pathogen", values_to = "count") %>%
      mutate(
        pathogen_label = unname(label_map[pathogen]),
        pct            = ifelse(total_tested > 0, count / total_tested * 100, 0),
        hover_text = paste0(
          "<b>", pathogen_label, "</b><br>",
          if (es) "Mes: " else "Month: ", month_chr, "<br>",
          if (es) "Cantidad: " else "Count: ", count, "<br>",
          if (es) "% de Muestreados: " else "% of Tested: ", round(pct, 1), "%<br>",
          if (es) "Total Muestreados: " else "Total Tested: ", total_tested
        ),
        hover_text = if_else(small_month,
                             suppressed_hover_month(pathogen_label, month_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (path in pathogens) {
      df_path <- plot_data %>% dplyr::filter(pathogen == path)
      p <- p %>%
        add_trace(
          data         = df_path,
          x            = ~month_start,
          y            = ~pct,
          type         = "bar",
          name         = label_map[[path]],
          marker       = list(color = color_map[[path]]),
          text         = ~hover_text,
          hoverinfo    = "text",
          textposition = "none"
        )
    }
    
    p %>%
      layout(
        barmode = "stack",
        xaxis   = month_xaxis(es),
        yaxis = list(
          title      = if (es) "% de Personas Muestreadas" else "% of People Tested",
          range      = c(0, 100),
          ticksuffix = "%"
        ),
        legend        = list(orientation = "h", x = 0, y = -0.4),
        hovermode     = "closest",
        margin        = list(b = 120),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  # closes deng_stacked_plot_tab6
  
  # ---- Symptom variables, labels, colors ------------------------------------
  symptom_vars_r <- c(
    "fiebre_38", "ante_fiebre", "tos_p", "malestar", "dolor_decabeza",
    "dolor_muscular_articulaciones", "odinofagia", "rinorrea", "conjuntivitis",
    "adenopatia", "disnea", "p_gusto", "perdida_olfato", "nausea_vomitos",
    "diarrea_r", "alt_conciencia", "estridor", "tiraje", "aleteo_nasal",
    "vomitos_diarrea", "ili"
  )
  
  symptom_vars_d <- c(
    "anorexia_d", "dolor_articular_d", "articulares_hinchados_d",
    "fatiga_d", "dolor_cabeza_d", "conjuntivitis_d", "diarrea_d",
    "dolor_abdominal_d", "enterorragia_d",
    "epistaxis_d", "sarpullido_d", "fiebre_d", "hemorragia_encías_d",
    "hemorragia_urinaria_d", "hemorragia_vaginal_d", "melena_d",
    "dolor_cuerpo_d", "petequias_d", "piel_fria_d", "sudoracion_d",
    "tos_d", "vomito_d", "vomito_sangre_d", "manifestaciones_neurologicas_d"
  )
  
  symptom_label_map_r_es <- c(
    "fiebre_38"                     = "Fiebre 38",
    "ante_fiebre"                   = "Antecedente de Fiebre",
    "tos_p"                         = "Tos",
    "malestar"                      = "Malestar",
    "dolor_decabeza"                = "Dolor de Cabeza",
    "dolor_muscular_articulaciones" = "Dolor Muscular/Articular",
    "odinofagia"                    = "Odinofagia",
    "rinorrea"                      = "Rinorrea",
    "conjuntivitis"                 = "Conjuntivitis",
    "adenopatia"                    = "Adenopatía",
    "disnea"                        = "Disnea",
    "p_gusto"                       = "Pérdida del Gusto",
    "perdida_olfato"                = "Pérdida del Olfato",
    "nausea_vomitos"                = "Náusea/Vómitos",
    "diarrea_r"                     = "Diarrea",
    "alt_conciencia"                = "Alteración de Conciencia",
    "estridor"                      = "Estridor",
    "tiraje"                        = "Tiraje",
    "aleteo_nasal"                  = "Aleteo Nasal",
    "vomitos_diarrea"               = "Vómitos/Diarrea",
    "ili"                           = "ILI"
  )
  
  symptom_label_map_r_en <- c(
    "fiebre_38"                     = "Fever 38",
    "ante_fiebre"                   = "History of Fever",
    "tos_p"                         = "Cough",
    "malestar"                      = "Malaise",
    "dolor_decabeza"                = "Headache",
    "dolor_muscular_articulaciones" = "Muscle/Joint Pain",
    "odinofagia"                    = "Sore Throat",
    "rinorrea"                      = "Runny Nose",
    "conjuntivitis"                 = "Conjunctivitis",
    "adenopatia"                    = "Swollen Lymph Nodes",
    "disnea"                        = "Shortness of Breath",
    "p_gusto"                       = "Loss of Taste",
    "perdida_olfato"                = "Loss of Smell",
    "nausea_vomitos"                = "Nausea/Vomiting",
    "diarrea_r"                     = "Diarrhea",
    "alt_conciencia"                = "Altered Consciousness",
    "estridor"                      = "Stridor",
    "tiraje"                        = "Chest Indrawing",
    "aleteo_nasal"                  = "Nasal Flaring",
    "vomitos_diarrea"               = "Vomiting/Diarrhea",
    "ili"                           = "ILI"
  )
  
  symptom_label_map_d_es <- c(
    "anorexia_d"                     = "Anorexia",
    "dolor_articular_d"              = "Dolor Articular",
    "articulares_hinchados_d"        = "Articulaciones Hinchadas",
    "fatiga_d"                       = "Fatiga",
    "dolor_cabeza_d"                 = "Dolor de Cabeza",
    "conjuntivitis_d"                = "Conjuntivitis",
    "diarrea_d"                      = "Diarrea",
    "dolor_abdominal_d"              = "Dolor Abdominal",
    "enterorragia_d"                 = "Enterorragia",
    "epistaxis_d"                    = "Epistaxis",
    "sarpullido_d"                   = "Sarpullido",
    "fiebre_d"                       = "Fiebre",
    "hemorragia_encías_d"            = "Hemorragia de Encías",
    "hemorragia_urinaria_d"          = "Hemorragia Urinaria",
    "hemorragia_vaginal_d"           = "Hemorragia Vaginal",
    "melena_d"                       = "Melena",
    "dolor_cuerpo_d"                 = "Dolor de Cuerpo",
    "petequias_d"                    = "Petequias",
    "piel_fria_d"                    = "Piel Fría",
    "sudoracion_d"                   = "Sudoración",
    "tos_d"                          = "Tos",
    "vomito_d"                       = "Vómito",
    "vomito_sangre_d"                = "Vómito con Sangre",
    "manifestaciones_neurologicas_d" = "Manifestaciones Neurológicas"
  )
  
  symptom_label_map_d_en <- c(
    "anorexia_d"                     = "Anorexia",
    "dolor_articular_d"              = "Joint Pain",
    "articulares_hinchados_d"        = "Swollen Joints",
    "fatiga_d"                       = "Fatigue",
    "dolor_cabeza_d"                 = "Headache",
    "conjuntivitis_d"                = "Conjunctivitis",
    "diarrea_d"                      = "Diarrhea",
    "dolor_abdominal_d"              = "Abdominal Pain",
    "enterorragia_d"                 = "Rectal Bleeding",
    "epistaxis_d"                    = "Nosebleed",
    "sarpullido_d"                   = "Rash",
    "fiebre_d"                       = "Fever",
    "hemorragia_encías_d"            = "Gum Bleeding",
    "hemorragia_urinaria_d"          = "Urinary Bleeding",
    "hemorragia_vaginal_d"           = "Vaginal Bleeding",
    "melena_d"                       = "Melena",
    "dolor_cuerpo_d"                 = "Body Pain",
    "petequias_d"                    = "Petechiae",
    "piel_fria_d"                    = "Cold Skin",
    "sudoracion_d"                   = "Sweating",
    "tos_d"                          = "Cough",
    "vomito_d"                       = "Vomiting",
    "vomito_sangre_d"                = "Vomiting Blood",
    "manifestaciones_neurologicas_d" = "Neurological Manifestations"
  )
  
  symptom_color_map_r <- setNames(
    colorRampPalette(RColorBrewer::brewer.pal(8, "Set2"))(length(symptom_vars_r)),
    symptom_vars_r
  )
  
  symptom_color_map_d <- setNames(
    colorRampPalette(RColorBrewer::brewer.pal(8, "Set2"))(length(symptom_vars_d)),
    symptom_vars_d
  )
  
  # ---- Symptom picker UIs ----------------------------------------------------
  output$symptoms_tab_resp_select_ui <- renderUI({
    es <- input$language_VFinca == "es"
    symptom_label_map_r <- if (es) symptom_label_map_r_es else symptom_label_map_r_en
    
    selectizeInput(
      "symptoms_tab_resp",
      if (es) "Síntomas Respiratorios (Promedio móvil de 3 semanas):" else "Respiratory Symptoms (3-week Rolling Average):",
      choices  = setNames(names(symptom_label_map_r), symptom_label_map_r),
      selected = c(symptom_vars_r[1:5], "ili"),
      multiple = TRUE
    )
  })
  
  output$symptoms_tab_deng_select_ui <- renderUI({
    es <- input$language_VFinca == "es"
    symptom_label_map_d <- if (es) symptom_label_map_d_es else symptom_label_map_d_en
    
    selectizeInput(
      "symptoms_tab_deng",
      if (es) "Síntomas de Dengue (Mensual):" else "Dengue Symptoms (Monthly):",
      choices  = setNames(names(symptom_label_map_d), symptom_label_map_d),
      selected = symptom_vars_d[1:5],
      multiple = TRUE
    )
  })
  
  # ---- Respiratory symptom incidence plot ------------------------------------
  output$symptom_inc_plot_resp <- renderPlotly({
    es <- input$language_VFinca == "es"
    symptom_label_map_r <- if (es) symptom_label_map_r_es else symptom_label_map_r_en
    selected_symptoms <- input$symptoms_tab_resp
    
    if (is.null(selected_symptoms) || length(selected_symptoms) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "Selecciona al menos un síntoma" else "Select at least one symptom"))
    }
    
    filtered_data <- vigifinca_symptoms_resp %>%
      mutate(week_start = as.Date(week_start)) %>%
      left_join(finca_flags("Resp"), by = c("lugar", "week_start")) %>%
      mutate(suppress_hover = coalesce(suppress_hover, TRUE)) %>%
      filter(
        lugar      == input$lugar_tab6,
        week_start >= as.Date(input$date_range_input_tab6[1]),
        week_start <= as.Date(input$date_range_input_tab6[2])
      )
    
    if (nrow(filtered_data) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    roll_cols <- paste0(selected_symptoms, "_roll")
    
    plot_data <- filtered_data %>%
      select(week_start, denom, suppress_hover, all_of(selected_symptoms), all_of(roll_cols)) %>%
      pivot_longer(
        cols      = all_of(roll_cols),
        names_to  = "symptom_col",
        values_to = "inc_value"
      ) %>%
      mutate(
        symptom       = sub("_roll$", "", symptom_col),
        symptom_label = unname(symptom_label_map_r[symptom]),
        raw_count     = mapply(function(sym, wk) {
          filtered_data[[sym]][filtered_data$week_start == wk][1]
        }, symptom, week_start),
        week_start_chr = as.character(week_start),
        hover_text = paste0(
          "<b>", symptom_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_value, 2), "<br>",
          if (es) "Casos: " else "Cases: ", raw_count, "<br>",
          if (es) "Denominador: " else "Denominator: ", denom
        )
      ) %>%
      mutate(
        hover_text = if_else(suppress_hover,
                             gihsn_suppressed_hover(symptom_label, week_start_chr, es),
                             hover_text)
      )
    
    p <- plot_ly()
    
    for (sym in selected_symptoms) {
      df_sym <- plot_data %>% dplyr::filter(symptom == sym)
      
      p <- p %>%
        add_trace(
          data      = df_sym,
          x         = ~week_start,
          y         = ~inc_value,
          type      = "scatter",
          mode      = "lines+markers",
          name      = symptom_label_map_r[[sym]],
          line      = list(color = symptom_color_map_r[[sym]], width = 2),
          marker    = list(color = symptom_color_map_r[[sym]], size = 5),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis = list(
          title = if (es) "Casos por 1,000 Personas" else "Cases per 1,000 People"
        ),
        annotations = list(
          list(
           text      = finca_footnote_symptoms(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -160,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.30, xanchor = "left", yanchor = "top", font = list(size = 11)),
        hovermode     = "closest",
        margin        = list(b = 280, t = 40, l = 60, r = 20),plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  # closes symptom_inc_plot_resp
  
  # ---- Dengue symptom incidence plot -----------------------------------------
  output$symptom_inc_plot_deng <- renderPlotly({
    es <- input$language_VFinca == "es"
    symptom_label_map_d <- if (es) symptom_label_map_d_es else symptom_label_map_d_en
    selected_symptoms <- input$symptoms_tab_deng
    
    if (is.null(selected_symptoms) || length(selected_symptoms) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "Selecciona al menos un síntoma" else "Select at least one symptom"))
    }
    
    filtered_data <- finca_symptoms_deng_monthly %>%
      filter(
        lugar       == input$lugar_tab6,
        month_start >= floor_date(as.Date(input$date_range_input_tab6[1]), "month"),
        month_start <= as.Date(input$date_range_input_tab6[2])
      )
    
    sym_cols <- intersect(selected_symptoms, names(filtered_data))
    
    if (nrow(filtered_data) == 0 || length(sym_cols) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available for this selection"))
    }
    
    p <- plot_ly()
    
    for (sym in sym_cols) {
      sym_label <- symptom_label_map_d[[sym]]
      inc_col   <- paste0(sym, "_inc_month")
      
      df_sym <- filtered_data %>%
        transmute(
          month_start, month_chr, small_month, person_months,
          inc_value = .data[[inc_col]],
          cases     = .data[[sym]]
        ) %>%
        mutate(
          hover_text = paste0(
            "<b>", sym_label, "</b><br>",
            if (es) "Mes: " else "Month: ", month_chr, "<br>",
            if (es) "Incidencia (por 1,000 personas-mes): " else "Incidence (per 1,000 person-months): ", round(inc_value, 2), "<br>",
            if (es) "Casos (mes): " else "Cases (month): ", cases, "<br>",
            if (es) "Denominador: " else "Denominator: ", person_months
          ),
          hover_text = if_else(small_month,
                               suppressed_hover_month(sym_label, month_chr, es),
                               hover_text)
        )
      
      p <- p %>%
        add_trace(
          data      = df_sym,
          x         = ~month_start,
          y         = ~inc_value,
          type      = "scatter",
          mode      = "lines+markers",
          name      = sym_label,
          line      = list(color = symptom_color_map_d[[sym]], width = 2),
          marker    = list(color = symptom_color_map_d[[sym]], size = 6),
          text      = ~hover_text,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = month_xaxis(es),
        yaxis = list(
          title = if (es) "Casos por 1,000 Personas-Mes" else "Cases per 1,000 Person-Months"
        ),
        annotations = list(
          list(
            text      = finca_footnote_monthly(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -170,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.35, xanchor = "left", yanchor = "top", font = list(size = 11)),
        hovermode     = "closest",
        margin        = list(b = 270, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })  
  
  # --------------------------------------------------------------------------
  #                   TAB 6b - VIGIFINCA PATHOGEN DEEP DIVE
  # --------------------------------------------------------------------------
  
  # ---- Tab 6b headers and titles ---------------------------------------------
  output$header_tab6b <- renderText({
    es <- input$language_tab6b == "es"
    if (es) "VigiFinca: Análisis Detallado por Patógeno" else "VigiFinca: Pathogen Deep Dive"
  })
  
  output$tab6b_positivity_title <- renderUI({
    es    <- input$language_tab6b == "es"
    label <- pathogen_label(input$pathogen_tab6b, es)
    tags$h3(
      if (es) paste("VigiFinca - Tasa de Positividad —", label) else paste("VigiFinca - Test Positivity —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab6b_incidence_title <- renderUI({
    es    <- input$language_tab6b == "es"
    label <- pathogen_label(input$pathogen_tab6b, es)
    tags$h3(
      if (es) paste("VigiFinca - Incidencia —", label) else paste("VigiFinca - Incidence —", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  output$tab6b_lugar_incidence_title <- renderUI({
    es      <- input$language_tab6b == "es"
    label   <- pathogen_label(input$pathogen_tab6b, es)
    monthly <- input$pathogen_tab6b %in% c("deng", "ali")
    tags$h3(
      if (es) paste0("VigiFinca - Incidencia por Lugar (", if (monthly) "Mensual" else "Promedio móvil de 3 semanas", ") — ", label)
      else paste0("VigiFinca - Incidence by Site (", if (monthly) "Monthly" else "3-week Rolling Average", ") — ", label),
      style = "font-weight: bold; text-align: center;"
    )
  })
  
  # ---- Tab 6b helpers --------------------------------------------------------
  pathogen_inc_roll_col_vf <- function(p) {
    switch(p,
           "flua"    = "inf_a_pos_inc_roll",
           "flub"    = "inf_b_pos_inc_roll",
           "flu_gen" = "flu_gen_inc_roll",
           "scv2"    = "scv2_pos_inc_roll",
           "rsv"     = "vsr_pos_inc_roll",
           "ili"     = "ari_inc_roll",
           "deng"    = "igm_pos_inc_roll",
           "ali"     = "ali_inc_roll"
    )
  }
  
  pathogen_inc_col_vf <- function(p) {
    switch(p,
           "flua"    = "inf_a_pos_inc",
           "flub"    = "inf_b_pos_inc",
           "flu_gen" = "flu_gen_inc",
           "scv2"    = "scv2_pos_inc",
           "rsv"     = "vsr_pos_inc",
           "ili"     = "ari_inc",
           "deng"    = "igm_pos_inc",
           "ali"     = "ali_inc"
    )
  }
  
  finca_pos_col <- function(p, roll = FALSE) {
    base <- switch(p,
                   "flua"    = "inf_a_pos",
                   "flub"    = "inf_b_pos",
                   "flu_gen" = "flu_gen_pos",
                   "scv2"    = "scv2_pos",
                   "rsv"     = "vsr_pos",
                   "ili"     = "ari",
                   "deng"    = "igm_pos",
                   "ali"     = "ali")
    if (is.null(base)) NULL else if (roll) paste0(base, "_roll") else base
  }
  
  lugar_label_map_vf <- c(
    "Overall"   = "Ambos Sitios / Overall",
    "Banasa"    = "Banasa",
    "Pantaleon" = "Pantaleon"
  )
  
  lugar_colors_vf <- c(
    "Overall"   = "#000000",
    "Banasa"    = "#1B9E77",
    "Pantaleon" = "#D95F02"
  )
  
  filtered_tab6b <- reactive({
    vigifinca_results_roll %>%
      filter(
        lugar      == "Overall",
        source     == "Resp",
        week_start >= as.Date(input$date_range_tab6b[1]),
        week_start <= as.Date(input$date_range_tab6b[2])
      ) %>%
      mutate(
        flu_gen_pos_roll = inf_a_pos_roll + inf_b_pos_roll,
        flu_gen_inc_roll = flu_gen_pos_roll / denom_roll,
        ari_inc_roll     = tested_inc_roll,
        ari_roll         = total_tested_roll,
        flu_gen_pos      = inf_a_pos + inf_b_pos,
        flu_gen_inc      = flu_gen_pos / denom,
        ari              = total_tested,
        ari_inc          = tested_inc,
        week_start_chr   = as.character(week_start)
      )
  })
  
  # ---- Graph 1: Positivity bar chart (weekly counts) -------------------------
  output$positivity_plot_tab6b <- renderPlotly({
    es    <- input$language_tab6b == "es"
    p_key <- input$pathogen_tab6b
    color <- pathogen_color[[p_key]]
    label <- pathogen_label(p_key, es)
    
    if (p_key %in% c("deng", "ali")) {
      d <- finca_month_view(p_key, input$date_range_tab6b[1], input$date_range_tab6b[2], "Overall")
      
      if (nrow(d) == 0) {
        return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
      }
      
      d <- d %>%
        mutate(
          pct_pos = ifelse(tested_n > 0, round(100 * pos_n / tested_n, 1), NA),
          hover_tested = paste0(
            "<b>", if (es) "Mes:" else "Month:", "</b> ", month_chr, "<br>",
            "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", tested_n, "<br>",
            "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_n, "<br>",
            "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
          ),
          hover_pos = paste0(
            "<b>", if (es) "Mes:" else "Month:", "</b> ", month_chr, "<br>",
            "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_n, "<br>",
            "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", tested_n, "<br>",
            "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
          ),
          hover_tested = if_else(small_month,
                                 suppressed_hover_month(if (es) "Total Muestreados" else "Total Tested", month_chr, es),
                                 hover_tested),
          hover_pos    = if_else(small_month,
                                 suppressed_hover_month(label, month_chr, es),
                                 hover_pos),
          tested_n     = if_else(small_month, NA_real_, as.numeric(tested_n)),
          pos_n        = if_else(small_month, NA_real_, as.numeric(pos_n))
        )
      
      return(
        plot_ly(d, x = ~month_start) %>%
          add_bars(
            y            = ~tested_n,
            name         = if (es) "Total Muestreados" else "Total Tested",
            marker       = list(color = "grey", opacity = 0.4),
            text         = ~hover_tested,
            hoverinfo    = "text",
            textposition = "none"
          ) %>%
          add_bars(
            y            = ~pos_n,
            name         = if (es) paste("Positivos —", label) else paste("Positive —", label),
            marker       = list(color = color),
            text         = ~hover_pos,
            hoverinfo    = "text",
            textposition = "none"
          ) %>%
          layout(
            barmode       = "overlay",
            xaxis         = month_xaxis(es),
            yaxis         = list(title = if (es) "# Muestreados (mes)" else "# Tested (month)"),
            legend        = list(orientation = "h", x = 0, y = -0.25),
            hovermode     = "closest",
            margin        = list(b = 80, t = 60),
            plot_bgcolor  = "white",
            paper_bgcolor = "white"
          )
      )
    }
    
    d <- filtered_tab6b()
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    d$pos_count         <- finca_get_num(d, finca_pos_col(p_key))
    d$total_tested_path <- as.numeric(d$total_tested)
    
    d <- d %>%
      mutate(
        pct_pos = ifelse(total_tested_path > 0, round(100 * pos_count / total_tested_path, 1), NA),
        hover_tested = paste0(
          "<b>", if (es) "Semana:" else "Week:", "</b> ", week_start_chr, "<br>",
          "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested_path, "<br>",
          "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
          "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
        ),
        hover_pos = paste0(
          "<b>", if (es) "Semana:" else "Week:", "</b> ", week_start_chr, "<br>",
          "<b>", if (es) "Total Positivos:" else "Total Positive:", "</b> ", pos_count, "<br>",
          "<b>", if (es) "Total Muestreados:" else "Total Tested:", "</b> ", total_tested_path, "<br>",
          "<b>", if (es) "% Positivos:" else "% Positive:", "</b> ", pct_pos, "%"
        )
      ) %>%
      mutate(
        hover_tested      = if_else(small_week,
                                    gihsn_suppressed_hover(if (es) "Total Muestreados" else "Total Tested",
                                                           week_start_chr, es),
                                    hover_tested),
        hover_pos         = if_else(small_week,
                                    gihsn_suppressed_hover(label, week_start_chr, es),
                                    hover_pos),
        total_tested_path = if_else(small_week, NA_real_, total_tested_path),
        pos_count         = if_else(small_week, NA_real_, pos_count)
      )
    
    plot_ly(d, x = ~week_start) %>%
      add_bars(
        y            = ~total_tested_path,
        name         = if (es) "Total Muestreados" else "Total Tested",
        marker       = list(color = "grey", opacity = 0.4),
        text         = ~hover_tested,
        hoverinfo    = "text",
        textposition = "none"
      ) %>%
      add_bars(
        y            = ~pos_count,
        name         = if (es) paste("Positivos —", label) else paste("Positive —", label),
        marker       = list(color = color),
        text         = ~hover_pos,
        hoverinfo    = "text",
        textposition = "none"
      ) %>%
      layout(
        barmode = "overlay",
        xaxis = list(
          title      = if (es) "Semana" else "Week",
          type       = "date",
          tickformat = "%b %Y",
          dtick      = "M1",
          tickangle  = -45,
          tickfont   = list(size = 10)
        ),
        yaxis         = list(title = if (es) "# Muestreados" else "# Tested"),
        legend        = list(orientation = "h", x = 0, y = -0.25),
        hovermode     = "closest",
        margin        = list(b = 80, t = 60),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  # ---- Graph 2: Incidence line chart (rolling solid + weekly dashed) ---------
  output$incidence_plot_tab6b <- renderPlotly({
    es       <- input$language_tab6b == "es"
    p_key    <- input$pathogen_tab6b
    color    <- pathogen_color[[p_key]]
    label    <- pathogen_label(p_key, es)
    
    if (p_key %in% c("deng", "ali")) {
      d <- finca_month_view(p_key, input$date_range_tab6b[1], input$date_range_tab6b[2], "Overall")
      
      if (nrow(d) == 0) {
        return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
      }
      
      d <- d %>%
        mutate(
          hover_text = paste0(
            "<b>", label, " — ", if (es) "mensual" else "monthly", "</b><br>",
            if (es) "Mes: " else "Month: ", month_chr, "<br>",
            if (es) "Incidencia (por 1,000 personas-mes): " else "Incidence (per 1,000 person-months): ", round(inc, 2), "<br>",
            finca_count_lines(pos_n, tested_n, es),
            if (es) "Denominador: " else "Denominator: ", person_months
          ),
          hover_text = if_else(small_month,
                               suppressed_hover_month(label, month_chr, es),
                               hover_text)
        )
      
      return(
        plot_ly(d, x = ~month_start) %>%
          add_trace(
            y         = ~inc,
            type      = "scatter",
            mode      = "lines+markers",
            name      = if (es) paste(label, "— mensual") else paste(label, "— monthly"),
            line      = list(color = color, width = 2),
            marker    = list(color = color, size = 6),
            text      = ~hover_text,
            hoverinfo = "text"
          ) %>%
          layout(
            xaxis = month_xaxis(es),
            yaxis = list(title = if (es) "Casos por 1,000 personas-mes" else "Cases per 1,000 person-months"),
            annotations = list(
              list(
                text      = finca_footnote_monthly(es),
                x         = 0,
                y         = 0,
                xref      = "paper",
                yref      = "paper",
                xanchor   = "left",
                yanchor   = "top",
                yshift    = -150,
                showarrow = FALSE,
                align     = "left",
                font      = list(size = 10, color = "gray")
              )
            ),
            legend        = list(orientation = "h", x = 0, y = -0.30),
            hovermode     = "closest",
            margin        = list(b = 250, t = 40, l = 60, r = 20),
            plot_bgcolor  = "white",
            paper_bgcolor = "white"
          )
      )
    }
    
    d        <- filtered_tab6b()
    col_roll <- pathogen_inc_roll_col_vf(p_key)
    col_raw  <- pathogen_inc_col_vf(p_key)
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    if (is.null(col_roll) || !(col_roll %in% names(d))) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos aún no disponibles") else paste(label, "- data not yet available")))
    }
    
    has_raw <- !is.null(col_raw) && col_raw %in% names(d)
    
    d$pos_n         <- finca_get_num(d, finca_pos_col(p_key))
    d$tested_n      <- as.numeric(d$total_tested)
    d$pos_roll_n    <- finca_get_num(d, finca_pos_col(p_key, roll = TRUE))
    d$tested_roll_n <- finca_get_num(d, "total_tested_roll")
    
    d <- d %>%
      mutate(
        inc_roll   = .data[[col_roll]] * 1000,
        hover_roll = paste0(
          "<b>", label, " — ", if (es) "promedio móvil (3 sem)" else "rolling avg (3-wk)", "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_roll, 2), "<br>",
          finca_count_lines(pos_roll_n, tested_roll_n, es, roll = TRUE),
          if (es) "Denominador: " else "Denominator: ", denom_roll
        )
      ) %>%
      mutate(
        hover_roll = if_else(suppress_hover,
                             gihsn_suppressed_hover(
                               paste0(label, " — ", if (es) "promedio móvil (3 sem)" else "rolling avg (3-wk)"),
                               week_start_chr, es),
                             hover_roll)
      )
    
    if (has_raw) {
      d <- d %>%
        mutate(
          inc_raw   = .data[[col_raw]] * 1000,
          hover_raw = paste0(
            "<b>", label, " — ", if (es) "semanal" else "weekly", "</b><br>",
            if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
            if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_raw, 2), "<br>",
            finca_count_lines(pos_n, tested_n, es),
            if (es) "Denominador: " else "Denominator: ", denom
          )
        ) %>%
        mutate(
          hover_raw = if_else(small_week,
                              gihsn_suppressed_hover(
                                paste0(label, " — ", if (es) "semanal" else "weekly"),
                                week_start_chr, es),
                              hover_raw)
        )
    }
    
    p <- plot_ly(d, x = ~week_start) %>%
      add_trace(
        y         = ~inc_roll,
        type      = "scatter",
        mode      = "lines+markers",
        name      = if (es) paste(label, "— promedio móvil") else paste(label, "— rolling avg"),
        line      = list(color = color, width = 2, dash = "solid"),
        marker    = list(color = color, size = 5),
        text      = ~hover_roll,
        hoverinfo = "text"
      )
    
    if (has_raw) {
      p <- p %>%
        add_trace(
          y         = ~inc_raw,
          type      = "scatter",
          mode      = "lines+markers",
          name      = if (es) paste(label, "— semanal") else paste(label, "— weekly"),
          line      = list(color = color, width = 2, dash = "dash"),
          marker    = list(color = color, size = 5, symbol = "circle-open"),
          text      = ~hover_raw,
          hoverinfo = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Mes" else "Month",
          type       = "date",
          dtick      = "M1",
          tickangle  = -45,
          tickformat = "%b %Y",
          tickfont   = list(size = 10)
        ),
        yaxis = list(title = if (es) "Casos por 1,000 personas" else "Cases per 1,000 people"),
        annotations = list(
          list(
            text      = finca_footnote(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -150,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.30),
        hovermode     = "closest",
        margin        = list(b = 250, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  # ---- Graph 3: Incidence by site (Overall vs Banasa vs Pantaleon) -----------
  output$lugar_incidence_plot_tab6b <- renderPlotly({
    es       <- input$language_tab6b == "es"
    p_key    <- input$pathogen_tab6b
    label    <- pathogen_label(p_key, es)
    lugar_levels <- c("Overall", "Banasa", "Pantaleon")
    
    if (p_key %in% c("deng", "ali")) {
      d <- finca_month_view(p_key, input$date_range_tab6b[1], input$date_range_tab6b[2])
      
      if (nrow(d) == 0) {
        return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
      }
      
      p <- plot_ly()
      
      for (lg in lugar_levels) {
        d_lg <- filter(d, lugar == lg)
        if (nrow(d_lg) == 0) next
        color    <- lugar_colors_vf[[lg]]
        lg_label <- lugar_label_map_vf[[lg]]
        
        d_lg <- d_lg %>%
          mutate(
            hover_text = paste0(
              "<b>", label, " | ", lg_label, "</b><br>",
              if (es) "Mes: " else "Month: ", month_chr, "<br>",
              if (es) "Incidencia (por 1,000 personas-mes): " else "Incidence (per 1,000 person-months): ", round(inc, 2), "<br>",
              finca_count_lines(pos_n, tested_n, es),
              if (es) "Denominador: " else "Denominator: ", person_months
            ),
            hover_text = if_else(small_month,
                                 suppressed_hover_month(paste0(label, " | ", lg_label), month_chr, es),
                                 hover_text)
          )
        
        p <- p %>%
          add_trace(
            data        = d_lg,
            x           = ~month_start,
            y           = ~inc,
            type        = "scatter",
            mode        = "lines+markers",
            name        = lg_label,
            legendgroup = lg,
            line        = list(color = color, width = 2, dash = if (lg == "Overall") "dash" else "solid"),
            marker      = list(color = color, size = 6),
            text        = ~hover_text,
            hoverinfo   = "text"
          )
      }
      
      return(
        p %>%
          layout(
            xaxis = month_xaxis(es),
            yaxis = list(title = if (es) "Casos por 1,000 personas-mes" else "Cases per 1,000 person-months"),
            annotations = list(
              list(
                text      = finca_footnote_monthly(es),
                x         = 0,
                y         = 0,
                xref      = "paper",
                yref      = "paper",
                xanchor   = "left",
                yanchor   = "top",
                yshift    = -150,
                showarrow = FALSE,
                align     = "left",
                font      = list(size = 10, color = "gray")
              )
            ),
            legend        = list(orientation = "h", x = 0, y = -0.3),
            hovermode     = "closest",
            margin        = list(b = 250, t = 40, l = 60, r = 20),
            plot_bgcolor  = "white",
            paper_bgcolor = "white"
          )
      )
    }
    
    col_roll <- pathogen_inc_roll_col_vf(p_key)
    
    d <- vigifinca_results_roll %>%
      filter(
        source     == "Resp",
        week_start >= as.Date(input$date_range_tab6b[1]),
        week_start <= as.Date(input$date_range_tab6b[2])
      ) %>%
      mutate(
        flu_gen_pos_roll = inf_a_pos_roll + inf_b_pos_roll,
        flu_gen_inc_roll = flu_gen_pos_roll / denom_roll,
        ari_inc_roll     = tested_inc_roll,
        ari_roll         = total_tested_roll,
        week_start_chr   = as.character(week_start)
      )
    
    if (nrow(d) == 0) {
      return(plotly_empty() %>% layout(title = if (es) "No hay datos disponibles" else "No data available"))
    }
    
    if (is.null(col_roll) || !(col_roll %in% names(d))) {
      return(plotly_empty() %>%
               layout(title = if (es) paste(label, "- datos aún no disponibles") else paste(label, "- data not yet available")))
    }
    
    d <- d %>% mutate(inc_roll = .data[[col_roll]] * 1000)
    d$pos_roll_n    <- finca_get_num(d, finca_pos_col(p_key, roll = TRUE))
    d$tested_roll_n <- finca_get_num(d, "total_tested_roll")
    
    p <- plot_ly()
    
    for (lg in lugar_levels) {
      d_lg <- filter(d, lugar == lg)
      if (nrow(d_lg) == 0) next
      color    <- lugar_colors_vf[[lg]]
      lg_label <- lugar_label_map_vf[[lg]]
      
      d_lg <- d_lg %>%
        mutate(hover_text = paste0(
          "<b>", label, " | ", lg_label, "</b><br>",
          if (es) "Semana: " else "Week: ", week_start_chr, "<br>",
          if (es) "Incidencia (por 1,000): " else "Incidence (per 1,000): ", round(inc_roll, 2), "<br>",
          finca_count_lines(pos_roll_n, tested_roll_n, es, roll = TRUE),
          if (es) "Denominador: " else "Denominator: ", denom_roll
        )) %>%
        mutate(hover_text = if_else(suppress_hover,
                                    gihsn_suppressed_hover(paste0(label, " | ", lg_label),
                                                           week_start_chr, es),
                                    hover_text))
      
      p <- p %>%
        add_trace(
          data        = d_lg,
          x           = ~week_start,
          y           = ~inc_roll,
          type        = "scatter",
          mode        = "lines+markers",
          name        = lg_label,
          legendgroup = lg,
          line        = list(color = color, width = 2, dash = if (lg == "Overall") "dash" else "solid"),
          marker      = list(color = color, size = 4),
          text        = ~hover_text,
          hoverinfo   = "text"
        )
    }
    
    p %>%
      layout(
        xaxis = list(
          title      = if (es) "Mes" else "Month",
          type       = "date",
          dtick      = "M1",
          tickangle  = -45,
          tickformat = "%b %Y",
          tickfont   = list(size = 10)
        ),
        yaxis = list(title = if (es) "Casos por 1,000 personas" else "Cases per 1,000 people"),
        annotations = list(
          list(
            text      = finca_footnote(es),
            x         = 0,
            y         = 0,
            xref      = "paper",
            yref      = "paper",
            xanchor   = "left",
            yanchor   = "top",
            yshift    = -150,
            showarrow = FALSE,
            align     = "left",
            font      = list(size = 10, color = "gray")
          )
        ),
        legend        = list(orientation = "h", x = 0, y = -0.3),
        hovermode     = "closest",
        margin        = list(b = 250, t = 40, l = 60, r = 20),
        plot_bgcolor  = "white",
        paper_bgcolor = "white"
      )
  })
  
  
  
  cdc_fichas_filtradas <- reactive({
    
    demo_lab_info %>%
      filter(
        between(
          f_visita_f,
          input$cdc_dates[1],
          input$cdc_dates[2]
        )
      )
    
  })
  
  
  cdc_fichas_filtradas <- reactive({
    
    demo_lab_info %>%
      filter(
        between(
          f_visita_f,
          input$cdc_dates[1],
          input$cdc_dates[2]
        )
      )
    
  })
  
  output$cdc_tabla_comunidad <- renderDT({
    
    datatable(conteo_comunidad)
    
  })
  
  output$cdc_tabla_participantes <- renderDT({
    
    datatable(conteo_individuo)
    
  })
  
  output$cdc_tabla_criterios <- renderDT({
    
    datatable(conteo_criterio)
    
  })
  
  output$cdc_tabla_fichas <- renderDT({
    
    cdc_fichas_filtradas() %>%
      count(sitio) %>%
      datatable()
    
  })
  
  output$cdc_tabla_lab <- renderDT({
    
    cdc_fichas_filtradas() %>%
      
      pivot_longer(
        cols = starts_with("virus_detectado"),
        names_to = "test",
        values_to = "result"
      ) %>%
      
      filter(result == "1") %>%
      
      mutate(
        test = recode(
          test,
          "virus_detectado___1" = "Negativo",
          "virus_detectado___6" = "Inválido",
          "virus_detectado___2" = "Influenza A",
          "virus_detectado___3" = "Influenza B",
          "virus_detectado___4" = "SARS-CoV-2",
          "virus_detectado___5" = "RSV"
        )
      ) %>%
      
      count(test) %>%
      
      datatable()
    
  })
  
}

shinyApp(ui, server)


# https://medium.com/@rami.krispin/deploy-shiny-app-on-github-pages-b4cbd433bdc