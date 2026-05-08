library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(here)

df <- read_excel(here("pent_diagnostic_lester2021_Lc_final_Temp_VF.xlsx")) 
# -------------------------------------------------------------------------
# UI
# -------------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Modèle Lester 2021 : Analyse Temporelle"),
  
  sidebarLayout(
    sidebarPanel(
      # --- SECTION IMPORT ---
      wellPanel(
        h4("1. Chargement Données"),
        fileInput("file1", "Fichier Excel (.xlsx) ou CSV", accept = c(".xlsx", ".csv")),
        helpText("Colonnes requises : nomlac, nolac, an, sup, prof_max, prof_moy, T_air, CPUE_Lc, Linf_Final"),
        
        # SÉLECTEURS EN CASCADE
        selectInput("lac_selector", "Sélectionner le Lac (Nom + No) :", choices = NULL),
        selectInput("annee_selector", "Sélectionner l'Année d'inventaire :", choices = NULL)
      ),
      
      # --- PARAMÈTRES MODIFIABLES ---
      h4("2. Paramètres de simulation"),
      helpText("Ces valeurs proviennent de l'année sélectionnée mais peuvent être modifiées pour tester des scénarios."),
      
      numericInput("sup", "Surface du lac (ha) :", value = 500),
      sliderInput("prof_max", "Profondeur Max (m) :", min = 5, max = 150, value = 25, step = 0.25),
      sliderInput("prof_moy", "Profondeur Moyenne (m) :", min = 2, max = 70, value = 8, step = 0.25),
      sliderInput("T_air", "Température de l'air (°C) :", min = -10, max = 30, value = 5, step = 0.1),
      
      hr(),
      h4("3. Biologie & Pêche"),
      checkboxInput("use_theo_linf", "Utiliser Linf théorique", value = TRUE),
      conditionalPanel(
        condition = "input.use_theo_linf == false",
        numericInput("Linf_input", "Linf observé (mm) :", value = 850)
      ),
      sliderInput("CPUE_Lc", "CPUE (Grands ind.) :", min = 0, max = 50, value = 4.5, step = 0.1),
      numericInput("q_val", "Coefficient q :", value = 0.36, step = 0.01)
    ),
    
    mainPanel(
      # --- INDICATEURS CLÉS (Pour l'année choisie) ---
      fluidRow(
        column(4, wellPanel(h4("B_rms (Cible)"), h2(textOutput("val_brms")), p("kg/ha"))),
        column(4, wellPanel(h4("B_obs (Actuel)"), h2(textOutput("val_bobs")), p("kg/ha"))),
        column(4, wellPanel(h4("Statut"), h2(textOutput("val_statut")), textOutput("val_ratio")))
      ),
      
      tabsetPanel(
        # Onglet 1 : Simulation ponctuelle
        tabPanel("Diagnostic (Année sélectionnée)", 
                 br(),
                 plotOutput("plot_gauge", height = "300px"),
                 h4("Détails Calculs :"),
                 tableOutput("table_details")
        ),
        
        # Onglet 2 : NOUVELLE FONCTIONNALITÉ -> Évolution
        tabPanel("Historique & Progression",
                 br(),
                 h4("Évolution des indicateurs au fil des inventaires"),
                 p("Ce graphique recalcule le modèle pour chaque année présente dans le fichier pour ce lac."),
                 plotOutput("plot_history", height = "450px"),
                 br(),
                 tableOutput("table_history")
        ),
        
        # Onglet 3 : Données brutes
        tabPanel("Données du fichier",
                 br(),
                 tableOutput("raw_data_table")
        )
      )
    )
  )
)

# -------------------------------------------------------------------------
# SERVER
# -------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # 1. CHARGEMENT ET NETTOYAGE
  dataset <- reactive({
    inFile <- input$file1
    
    # --- LOGIQUE DE CHARGEMENT ---
    if (is.null(inFile)) {
      # CAS A : Pas de fichier uploadé par l'utilisateur
      # On regarde si le fichier par défaut existe dans le dossier de l'app
      default_file <- "pent_diagnostic_lester2021_Lc_final_Temp_VF.xlsx"
      
      if(file.exists(default_file)) {
        # Si oui, on le charge automatiquement
        df <- read_excel(default_file)
      } else {
        # Si non, on ne retourne rien (ou on pourrait retourner demo_data)
        return(NULL) 
      }
      
    } else {
      # CAS B : L'utilisateur a glissé un fichier dans l'interface
      # On charge ce fichier spécifique
      ext <- tools::file_ext(inFile$name)
      if(ext == "xlsx"){
        df <- read_excel(inFile$datapath)
      } else {
        df <- read.csv(inFile$datapath)
      }
    }
    
    # --- LOGIQUE DE NETTOYAGE (Commune aux deux cas) ---
    # On applique les mêmes conversions, peu importe d'où vient le fichier
    df_clean <- df %>%
      mutate(
        Surface_ha  = as.numeric(sup),
        Prof_Max_m  = as.numeric(prof_max),
        Prof_Moy_m  = as.numeric(prof_moy),
        Temp_Air_C  = as.numeric(T_air),
        CPUE_Lc     = as.numeric(CPUE_Lc),
        Linf_Obs_mm = as.numeric(Linf_Final),
        an          = as.numeric(an),
        # Création de l'identifiant unique pour le menu déroulant
        Lac_ID      = paste0(nomlac, " (#", nolac, ")")
      ) %>%
      # Sécurité : on enlève les lignes qui n'auraient pas de nom ou de numéro
      filter(!is.na(Lac_ID))
    
    return(df_clean)
  })
  
  # 2. MISE À JOUR LISTE DES LACS
  observe({
    df <- dataset()
    req(df)
    updateSelectInput(session, "lac_selector", choices = unique(df$Lac_ID))
  })
  
  # 3. MISE À JOUR LISTE DES ANNÉES (Basé sur le lac choisi)
  observeEvent(input$lac_selector, {
    df <- dataset()
    req(df)
    
    annees_dispo <- df %>% 
      filter(Lac_ID == input$lac_selector) %>%
      arrange(an) %>%
      pull(an)
    
    updateSelectInput(session, "annee_selector", choices = unique(annees_dispo))
  })
  
  # 4. REMPLISSAGE DES SLIDERS (Quand on change Lac OU Année)
  observeEvent(c(input$lac_selector, input$annee_selector), {
    df <- dataset()
    req(df, input$lac_selector, input$annee_selector)
    
    # On isole la ligne précise (Lac X à l'année Y)
    selected_row <- df %>% 
      filter(Lac_ID == input$lac_selector, an == input$annee_selector) %>% 
      slice(1)
    
    req(nrow(selected_row) > 0)
    
    # Fonction safe
    safe_val <- function(val, def) { if(is.na(val) || !is.numeric(val)) return(def) else return(val) }
    
    updateNumericInput(session, "sup", value = safe_val(selected_row$sup, 500))
    updateSliderInput(session, "prof_max", value = safe_val(selected_row$prof_max, 25))
    updateSliderInput(session, "prof_moy", value = safe_val(selected_row$prof_moy, 8))
    updateSliderInput(session, "T_air", value = safe_val(selected_row$T_air, 16.5))
    updateSliderInput(session, "CPUE_Lc", value = safe_val(selected_row$CPUE_Lc, 4.5))
    
    # Gestion Linf
    linf_val <- selected_row$Linf_Final
    if (!is.na(linf_val) && linf_val > 0) {
      updateCheckboxInput(session, "use_theo_linf", value = FALSE)
      updateNumericInput(session, "Linf_input", value = linf_val)
    } else {
      updateCheckboxInput(session, "use_theo_linf", value = TRUE)
    }
  })
  
  # 5. CALCUL SIMULATION (Pour l'année sélectionnée / Sliders actuels)
  sim_current <- reactive({
    req(input$sup) # Attend que les inputs soient chargés
    
    A <- input$sup
    Dmax <- input$prof_max
    Dmn <- input$prof_moy
    if(Dmn >= Dmax) Dmn <- Dmax - 0.1
    
    T_air <- input$T_air
    CPUE_Lc <- input$CPUE_Lc
    q <- input$q_val
    
    # Calculs de base
    DR <- Dmax / Dmn
    Dth <- 3.26 * (A^0.109) * (Dmn^0.213) * exp(-0.0263 * T_air)
    term_geo <- 1 - (Dth / Dmax)
    if(term_geo <= 0) term_geo <- 0.00001
    pVhy <- term_geo^DR
    pVeb <- exp(-4.63 * pVhy)
    S_habitat <- 1 / (1 + exp(2.47 + (0.386 * T_air) - (16.8 * pVhy)))
    
    if(input$use_theo_linf) {
      Linf_used <- 957 * (1 - exp(-0.14 * (1 + log(A))))
    } else {
      Linf_used <- input$Linf_input
      if(is.na(Linf_used)) Linf_used <- 850
    }
    Winf_used <- (Linf_used / 451)^3.2
    
    B_rms <- (8.47 * Dmn * pVeb * S_habitat) / (Winf_used^1.33)
    B_obs <- (CPUE_Lc * pVhy) / q
    Ratio <- B_obs / B_rms
    
    Statut <- case_when(is.na(Ratio) ~ "?", Ratio >= 1 ~ "Sain", Ratio >= 0.5 ~ "Prudence", TRUE ~ "Surexploité")
    
    list(B_rms=B_rms, B_obs=B_obs, Ratio=Ratio, Statut=Statut, pVhy=pVhy, S_habitat=S_habitat, Dth=Dth)
  })
  
  # 6. CALCUL HISTORIQUE (Recalcul pour TOUTES les années du lac sélectionné)
  sim_history <- reactive({
    df <- dataset()
    req(df, input$lac_selector)
    
    # On prend toutes les années de ce lac
    df_lac <- df %>% filter(Lac_ID == input$lac_selector)
    
    # On applique la formule Lester à chaque ligne
    # Note : On utilise les valeurs du fichier Excel pour l'historique, pas les sliders !
    df_res <- df_lac %>%
      rowwise() %>%
      mutate(
        # Physique
        DR = prof_max / prof_moy,
        Dth = 3.26 * (sup^0.109) * (prof_moy^0.213) * exp(-0.0263 * T_air),
        term_geo = max(0.00001, 1 - (Dth / prof_max)),
        pVhy = term_geo^DR,
        pVeb = exp(-4.63 * pVhy),
        S_habitat = 1 / (1 + exp(2.47 + (0.386 * T_air) - (16.8 * pVhy))),
        
        # Bio
        Linf_Final = ifelse(is.na(Linf_Final) | Linf_Final == 0, 
                            957 * (1 - exp(-0.14 * (1 + log(sup)))), 
                            Linf_Final),
        Winf = (Linf_Final / 451)^3.2,
        
        # Résultats
        B_rms = (8.47 * prof_moy * pVeb * S_habitat) / (Winf^1.33),
        B_obs = (CPUE_Lc * pVhy) / input$q_val, # On utilise le q du slider car c'est un paramètre de gestion
        Ratio = B_obs / B_rms,
        Statut = case_when(Ratio >= 1 ~ "Sain", Ratio >= 0.5 ~ "Prudence", TRUE ~ "Surexploité")
      ) %>% ungroup()
    
    return(df_res)
  })
  
  # --- RENDU DES SORTIES ---
  
  # Textes
  output$val_brms <- renderText({ format(round(sim_current()$B_rms, 2), nsmall=2) })
  output$val_bobs <- renderText({ format(round(sim_current()$B_obs, 2), nsmall=2) })
  output$val_statut <- renderText({ sim_current()$Statut })
  output$val_ratio <- renderText({ paste0(round(sim_current()$Ratio * 100, 1), "%") })
  
  # Plot Jauge (Actuel)
  output$plot_gauge <- renderPlot({
    d <- sim_current()
    max_val <- max(d$B_rms * 1.5, d$B_obs * 1.2, na.rm=T)
    if(is.infinite(max_val) | is.na(max_val)) max_val <- 10
    
    df_plot <- data.frame(Type = c("Cible (RMS)", "Actuel (Obs)"), Valeur = c(d$B_rms, d$B_obs),
                          Fill = c("grey70", ifelse(d$Ratio >= 1, "#009E73", ifelse(d$Ratio >= 0.5, "#E69F00", "#D55E00"))))
    
    ggplot(df_plot, aes(x = Type, y = Valeur, fill = Fill)) +
      geom_col(width = 0.5) + scale_fill_identity() +
      geom_hline(yintercept = d$B_rms, linetype = "dashed") +
      theme_minimal() + labs(y = "Biomasse (kg/ha)", title = paste("Année", input$annee_selector))
  })
  
  # Details Table
  output$table_details <- renderTable({
    d <- sim_current()
    data.frame(Param = c("Vol. Hypo (pVhy)", "Habitat (S)", "Prof. Thermocline"), 
               Val = c(d$pVhy, d$S_habitat, d$Dth))
  })
  
  # PLOT HISTORIQUE (NOUVEAU)
  output$plot_history <- renderPlot({
    hist_data <- sim_history()
    req(nrow(hist_data) > 0)
    
    # Transformation long format pour ggplot
    df_long <- hist_data %>%
      select(an, B_rms, B_obs) %>%
      pivot_longer(cols = c("B_rms", "B_obs"), names_to = "Type", values_to = "Biomasse")
    
    ggplot(df_long, aes(x = an, y = Biomasse, color = Type, group = Type)) +
      # Zone de surexploitation (fond rouge sous 50% du Brms moyen)
      # C'est visuel approximatif
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      scale_color_manual(values = c("B_rms" = "black", "B_obs" = "#0072B2")) +
      scale_x_continuous(breaks = unique(hist_data$an)) + # Force les années entières
      labs(title = paste("Historique :", input$lac_selector),
           subtitle = "Comparaison Capacité (B_rms) vs Observation (B_obs)",
           x = "Année d'inventaire", y = "Biomasse (kg/ha)") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom")
  })
  
  output$table_history <- renderTable({
    sim_history() %>% 
      select(Année=an, CPUE=CPUE_Lc, B_rms, B_obs, Statut) %>%
      mutate(B_rms = round(B_rms, 2), B_obs = round(B_obs, 2))
  })
  
  output$raw_data_table <- renderTable({ head(dataset(), 10) })
}

shinyApp(ui, server)
