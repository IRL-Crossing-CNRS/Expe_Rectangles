suppressPackageStartupMessages(library(shiny))
suppressPackageStartupMessages(library(ggplot2))
suppressPackageStartupMessages(library(munsell))
suppressPackageStartupMessages(library(tibble))
suppressPackageStartupMessages(library(jsonlite))

# --- Génération Stimuli V7 (Strict 60/25/15 Clusters) ---
# NOUVEAU : La graine (seed) a été supprimée des arguments pour assurer
# une génération 100% aléatoire, comme requis par le Preregistration (Sec 2.1)
generer_donnees <- function(n, type) {
  n <- as.numeric(n)
  
  if (type == "Uniform") {
    valeurs <- seq(15, 85, length.out = n)
    return(sample(valeurs))
  }
  
  if (type == "Gaussian") {
    valeurs <- rnorm(n, mean = 50, sd = 20.21)
    valeurs <- pmax(10, pmin(90, valeurs))
    return(valeurs)
  }
  
  n_bas <- round(n * 0.60)
  n_mid <- round(n * 0.25)
  n_top <- round(n * 0.15)
  
  # Correction for rounding errors to ensure sum is exactly n
  while((n_bas + n_mid + n_top) < n) n_bas <- n_bas + 1
  while((n_bas + n_mid + n_top) > n) n_bas <- n_bas - 1
  
  if (type == "Trimodal T") {
    cluster_bas <- rnorm(n_bas, mean = 25.7, sd = 1.5) 
    cluster_mid <- rnorm(n_mid, mean = 58.0, sd = 1.5) 
    cluster_top <- rnorm(n_top, mean = 74.3, sd = 1.5) 
    valeurs <- c(cluster_bas, cluster_mid, cluster_top)
    return(sample(valeurs))
  } 
  
  if (type == "Trimodal S") {
    cluster_bas <- rnorm(n_bas, mean = 25.7, sd = 1.5) 
    cluster_mid <- rnorm(n_mid, mean = 42.0, sd = 1.5) 
    cluster_top <- rnorm(n_top, mean = 74.3, sd = 1.5) 
    valeurs <- c(cluster_bas, cluster_mid, cluster_top)
    return(sample(valeurs))
  }
}

# --- UI ---
ui <- fluidPage(
  tags$head(
    tags$script(HTML("
      Shiny.addCustomMessageHandler('send_data_to_supabase', function(message) {
        fetch(message.url, {
          method: 'POST',
          headers: { 
            'Content-Type': 'application/json',
            'apikey': message.apikey,
            'Authorization': 'Bearer ' + message.apikey,
            'Prefer': 'return=representation'
          },
          body: JSON.stringify({ payload: message.data }) 
        });
      });
    ")),
    tags$style(HTML("
    body { background-color: #f4f7f6; font-family: 'Segoe UI', sans-serif; }
    .centered-container { display: flex; flex-direction: column; align-items: center; justify-content: center; min-height: 95vh; }
    .content-card { background: white; padding: 50px; border-radius: 20px; box-shadow: 0 10px 30px rgba(0,0,0,0.05) ; width: 95%; max-width: 900px; text-align: center; }
    .btn-action { padding: 12px 45px; border-radius: 30px; font-weight: 600; border: none; transition: 0.3s; margin-top: 25px; }
    .btn-start { background-color: #2c3e50; color: white; }
    .btn-next { background-color: #27ae60; color: white; }
    .error-msg { color: #e74c3c; font-weight: bold; margin-top: 15px; }
    .likert-container { margin: 40px auto; width: 100%; max-width: 600px; display: flex; flex-direction: column; align-items: center; }
    .label-row-likert { display: flex; justify-content: space-between; width: 100%; max-width: 550px; color: #7f8c8d; font-weight: 500; margin-top: 20px; }
  "))),
  
  div(class = "centered-container",
      div(class = "content-card",
          
          # Page d'accueil
          conditionalPanel(condition = "output.phase == 'welcome'", 
                           div(style = "padding: 20px 0;",
                               tags$div(style = "font-size: 4.5em; margin-bottom: 20px; animation: wave 2s infinite;", "👋"),
                               h1("Welcome!", style = "font-weight: 700; color: #2c3e50; margin-bottom: 25px; font-size: 2.8em;"), 
                               p("Thank you for participating in our study! In this experiment, you will be shown rectangles of varying sizes and will be asked to select some of them using your mouse.", 
                                 style = "font-size: 1.3em; color: #34495e; max-width: 680px; margin: 0 auto 25px auto; line-height: 1.6; font-weight: 400;"),
                               p("Please select all of the required rectangles as instructed during the trials.",
                                 style = "font-size: 1.2em; color: #34495e; max-width: 680px; margin: 0 auto 25px auto; line-height: 1.6;"),
                               p("🖥️ Please ensure you are using a computer (desktop or laptop). This experiment requires a computer screen for a proper visual layout and correct display.", 
                                 style = "font-size: 1.2em; color: #2c3e50; font-weight: 500; max-width: 680px; margin: 0 auto 25px auto; line-height: 1.6;"),
                               p("⚠️ Important: Please maximize your browser window to full screen to ensure the best display before starting.", 
                                 style = "font-size: 1.1em; color: #e67e22; font-style: italic; margin-bottom: 35px; font-weight: 500;"),
                               actionButton("go_setup_btn", "Next", class = "btn-action btn-start", style = "font-size: 1.25em; padding: 15px 65px; box-shadow: 0 4px 15px rgba(44, 62, 80, 0.2);")
                           )
          ),
          
          # Questionnaire
          conditionalPanel(condition = "output.phase == 'setup'", 
                           h1("Fill in this short survey before starting"), 
                           br(), 
                           div(style = "max-width: 300px; margin: 0 auto; text-align: left;", 
                               numericInput("age", "Age:", value = NA, min = 18, max = 100), 
                               selectInput("sex", "Sex / Gender:", choices = c("", "Female", "Male", "Other", "Prefer not to say")), 
                               textInput("nationality", "Nationality:", value = "") 
                           ), 
                           uiOutput("setup_warning"), 
                           actionButton("start_btn", "Start", class = "btn-action btn-start")
          ),
          
          # Zone d'expérience
          conditionalPanel(condition = "output.phase == 'selection'", 
                           uiOutput("dynamic_instruction"), 
                           plotOutput("dist_plot", click = "plot_click", height = "450px"), 
                           uiOutput("selection_warning"), 
                           actionButton("confirm_btn", "Confirm Selection", class = "btn-action btn-next")
          ),
          
          # Échelle de certitude (RESTAURÉE SUR 100%)
          conditionalPanel(condition = "output.phase == 'certainty'", 
                           h2("How confident are you?"), 
                           div(class = "likert-container", 
                               sliderInput("conf_score", label = NULL, min = 0, max = 100, value = 50, step = 1, width = "100%", post = "%"), 
                               div(class = "label-row-likert", span("0% - Not confident"), span("100% - Very confident"))
                           ), 
                           actionButton("next_btn", "Submit & Continue", class = "btn-action btn-start")
          ),
          
          # Survey Final (Feedback)
          conditionalPanel(condition = "output.phase == 'comments'", 
                           h2("We value your feedback"),
                           p("We appreciate your participation. Please use the space below to report any technical issues, share feedback, or provide comments regarding your experience. Your input is highly valued.", 
                             style = "font-size: 1.1em; color: #34495e; max-width: 650px; margin: 0 auto 20px auto;"),
                           textAreaInput("final_comment", label = NULL, placeholder = "Your comments or concerns here...", width = "100%", rows = 5),
                           actionButton("submit_comment_btn", "Submit & Finish", class = "btn-action btn-start")
          ),
          
          # Fin
          conditionalPanel(condition = "output.phase == 'end'", h1("Finished"), p("Thank you for your participation!"), br(), tags$a(href = "https://app.prolific.com/submissions/complete?cc=CBBY9X3C", "Click here to validate your submission and return to Prolific", class = "btn-action btn-next", style = "display: inline-block; text-decoration: none;"))
      )
  )
)

server <- function(input, output, session) {
  rv <- reactiveValues(phase = "welcome", trial = 1, start_time = NULL, current_data = NULL, results = data.frame(), trial_list = NULL, show_error = FALSE, click_history = c(), part_id = NULL, condition = NULL, age = NULL, sex = NULL, nationality = NULL)
  
  output$phase <- renderText({ rv$phase })
  outputOptions(output, "phase", suspendWhenHidden = FALSE)
  
  output$dynamic_instruction <- renderUI({ 
    txt <- ifelse(rv$condition == "tall", "Select the tall rectangles.", "Select the tallest rectangles.")
    h2(txt) 
  })
  
  observe({ 
    query <- parseQueryString(session$clientData$url_search)
    if (!is.null(query[['PROLIFIC_PID']])) { rv$part_id <- query[['PROLIFIC_PID']] } else { rv$part_id <- paste0("TEST_", sample(1000:9999, 1)) }
    if (is.null(rv$condition)) { rv$condition <- sample(c("tall", "tallest"), 1) } 
  })
  
  observeEvent(input$go_setup_btn, { rv$phase <- "setup" })
  
  observeEvent(input$start_btn, { 
    if (is.na(input$age) || input$sex == "" || trimws(input$nationality) == "") { rv$show_error <- TRUE } 
    else { 
      rv$age <- input$age; rv$sex <- input$sex; rv$nationality <- input$nationality; rv$show_error <- FALSE
      shapes <- c("Uniform", "Gaussian", "Trimodal T", "Trimodal S"); orders <- c("shuffled", "ordered"); sizes  <- c(12, 24, 36, 48)
      design <- expand.grid(shape = shapes, order = orders, size = sizes)
      rv$trial_list <- design[sample(nrow(design)), ]; rv$phase <- "selection" 
    } 
  })
  
  output$setup_warning <- renderUI({ if (rv$show_error && rv$phase == "setup") div(class="error-msg", "Please fill in all fields to continue.") })
  
  observe({ 
    if (rv$phase == "selection" && is.null(rv$current_data)) { 
      trial_info <- rv$trial_list[rv$trial, ]; 
      # NOUVEAU : Appel totalement aléatoire (sans seed contrainte)
      hauteurs <- generer_donnees(trial_info$size, trial_info$shape)
      if (trial_info$order == "ordered") hauteurs <- sort(hauteurs) 
      
      rangs <- rank(hauteurs)
      rv$current_data <- data.frame(id = 1:length(hauteurs), height = hauteurs, size_rank = rangs, selected = FALSE, display_pos = 1:length(hauteurs))
      rv$click_history <- c(); rv$start_time <- Sys.time(); rv$show_error <- FALSE 
    } 
  })
  
  observeEvent(input$plot_click, { 
    req(rv$current_data); pos <- round(input$plot_click$x); val_y <- input$plot_click$y
    if (pos %in% rv$current_data$display_pos) { 
      idx <- which(rv$current_data$display_pos == pos)
      if (val_y <= rv$current_data$height[idx]) { 
        rv$current_data$selected[idx] <- !rv$current_data$selected[idx]
        if (rv$current_data$selected[idx]) { rv$click_history <- c(rv$click_history, idx) } else { rv$click_history <- rv$click_history[rv$click_history != idx] }
        rv$show_error <- FALSE 
      } 
    } 
  })
  
  output$selection_warning <- renderUI({ if (rv$show_error) div(class="error-msg", "Please select at least one rectangle to continue.") })
  
  output$dist_plot <- renderPlot({ 
    req(rv$current_data)
    ggplot(rv$current_data, aes(x = display_pos, y = height, fill = selected)) + 
      geom_bar(stat = "identity", width = 0.8, color = "transparent") + 
      scale_fill_manual(values = c("FALSE" = "#95a5a6", "TRUE" = "#3498db")) + 
      theme_void() + ylim(0, 100) + theme(legend.position = "none") 
  })
  
  observeEvent(input$confirm_btn, { if (sum(rv$current_data$selected) > 0) { rv$phase <- "certainty"; rv$show_error <- FALSE } else { rv$show_error <- TRUE } })
  
  observeEvent(input$next_btn, { 
    duration <- as.numeric(difftime(Sys.time(), rv$start_time, units = "secs")); trial_info <- rv$trial_list[rv$trial, ]; all_data <- rv$current_data
    pres_ranks <- paste(all_data$size_rank, collapse = ","); pres_heights <- paste(round(all_data$height, 2), collapse = ",")
    sel_ranks <- paste(all_data$size_rank[rv$click_history], collapse = ","); sel_heights <- paste(round(all_data$height[rv$click_history], 2), collapse = ",")
    sel_pos <- paste(rv$click_history, collapse = ",")
    val_mean_sel <- ifelse(length(rv$click_history) > 0, mean(all_data$height[rv$click_history]), NA)
    val_min_sel <- ifelse(length(rv$click_history) > 0, min(all_data$height[rv$click_history]), NA)
    
    res <- data.frame(p_id = rv$part_id, linguistic_form = rv$condition, age = rv$age, sex = rv$sex, nationality = rv$nationality, dist_type = trial_info$shape, pres_order = trial_info$order, set_size = trial_info$size, trial_num = rv$trial, time_sec = round(duration, 2), confidence = input$conf_score, mean_total = mean(all_data$height), sd_total = sd(all_data$height), median_total = median(all_data$height), count_sel = length(rv$click_history), mean_sel = val_mean_sel, min_height_sel = val_min_sel, presentation_ranks = pres_ranks, presentation_heights = pres_heights, selection_ranks = sel_ranks, selection_heights = sel_heights, selection_positions = sel_pos, final_comment = "")
    
    rv$results <- rbind(rv$results, res)
    donnees_json <- jsonlite::toJSON(as.list(res), auto_unbox = TRUE)
    url_supabase <- "https://qxtwohbxebliooeaypez.supabase.co/rest/v1/data_tall_tallest" 
    cle_supabase <- "eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJzdXBhYmFzZSIsInJlZiI6InF4dHdvaGJ4ZWJsaW9vZWF5cGV6Iiwicm9sZSI6ImFub24iLCJpYXQiOjE3Nzk1NjgwMTcsImV4cCI6MjA5NTE0NDAxN30.OKqzq8_li-YX5oKuK7VbpDCzPtsQK5kBHlE08M43QeY"
    
    session$sendCustomMessage("send_data_to_supabase", list(url = url_supabase, apikey = cle_supabase, data = donnees_json)) 
    
    if (rv$trial < nrow(rv$trial_list)) { 
      rv$trial <- rv$trial + 1; rv$current_data <- NULL; rv$phase = "selection"; updateSliderInput(session, "conf_score", value = 50) 
    } else { 
      rv$phase <- "comments" 
    } 
  })
  
  observeEvent(input$submit_comment_btn, {
    res_comment <- data.frame(p_id = rv$part_id, linguistic_form = rv$condition, age = rv$age, sex = rv$sex, nationality = rv$nationality, dist_type = "COMMENT", pres_order = "", set_size = NA, trial_num = 999, time_sec = NA, confidence = NA, mean_total = NA, sd_total = NA, median_total = NA, count_sel = NA, mean_sel = NA, min_height_sel = NA, presentation_ranks = "", presentation_heights = "", selection_ranks = "", selection_heights = "", selection_positions = "", final_comment = input$final_comment)
    donnees_json_c <- jsonlite::toJSON(as.list(res_comment), auto_unbox = TRUE)
    url_supabase <- "https://qxtwohbxebliooeaypez.supabase.co/rest/v1/data_tall_tallest" 
    cle_supabase <- "eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJpc3MiOiJzdXBhYmFzZSIsInJlZiI6InF4dHdvaGJ4ZWJsaW9vZWF5cGV6Iiwicm9sZSI6ImFub24iLCJpYXQiOjE3Nzk1NjgwMTcsImV4cCI6MjA5NTE0NDAxN30.OKqzq8_li-YX5oKuK7VbpDCzPtsQK5kBHlE08M43QeY"
    
    session$sendCustomMessage("send_data_to_supabase", list(url = url_supabase, apikey = cle_supabase, data = donnees_json_c)) 
    rv$phase <- "end"
  })
}
shinyApp(ui, server)

