

#setwd("~/Desktop/R Projects/Zwift Data/Zwift App")

source("zwift_global_v3.R")

course_choices <- setNames(
    courses$slug,
    paste0(courses$course_name, " (", courses$distance_km, " km, ", courses$elevation_m, "m)")
)

ui <- page_sidebar(
    title = "Zwift Race Setup Optimizer",
    theme = bs_theme(bootswatch = "flatly", primary = "#fc6719"),
    
    sidebar = sidebar(
        width = 320,
        h5("1. Course & Race Format"),
        selectizeInput("course_slug", "Select Course:", choices = course_choices, selected = "what-yumezi-were-lost"),
        checkboxInput("is_race", "Mass-Start Race (Pack Drafting)", value = TRUE),
        
        hr(),
        h5("2. Rider Metrics"),
        numericInput("weight_kg", "Rider Weight (kg):", value = 75, min = 35, max = 150, step = 0.5),
        numericInput("ftp_watts", "Rider FTP / Race Power (W):", value = 285, min = 80, max = 600, step = 5),
        textOutput("w_kg_display")
    ),
    
    # Shared Course Profile Banner
    wellPanel(
        uiOutput("course_summary_ui")
    ),
    
    # Two-Tab Navigation Panel
    navset_tab(
        nav_panel(
            title = "Head-to-Head Comparison",
            br(),
            layout_columns(
                col_widths = c(6, 6),
                wellPanel(
                    h5("Setup A", style = "color: #fc6719; font-weight: bold;"),
                    selectInput("frame_a", "Frame A:", choices = frames$frame_name, selected = "Specialized S-Works Tarmac SL8"),
                    sliderInput("stage_a", "Upgrade Stage (0 = Stock, 5 = Max):", min = 0, max = 5, value = 5, step = 1),
                    selectInput("wheel_a", "Wheelset A:", choices = wheels_all$wheel_name, selected = "Princeton Wake 6560")
                ),
                wellPanel(
                    h5("Setup B", style = "font-weight: bold;"),
                    selectInput("frame_b", "Frame B:", choices = frames$frame_name, selected = "Specialized S-Works Tarmac SL9"),
                    sliderInput("stage_b", "Upgrade Stage (0 = Stock, 5 = Max):", min = 0, max = 5, value = 3, step = 1),
                    selectInput("wheel_b", "Wheelset B:", choices = wheels_all$wheel_name, selected = "Enve SES 4.5 PRO")
                )
            ),
            br(),
            uiOutput("winner_banner"),
            tableOutput("comparison_table")
        ),
        
        nav_panel(
            title = "Top 10 Leaderboard",
            br(),
            layout_columns(
                col_widths = c(6, 6),
                sliderInput("top10_stage", "Evaluate All Frames at Stage:", min = 0, max = 5, value = 5, step = 1),
                checkboxInput("top10_halo", "Include Halo Bikes (Tron, Project 74, etc.)", value = FALSE)
            ),
            tableOutput("top10_table")
        )
    )
)

server <- function(input, output, session) {
    
    output$w_kg_display <- renderText({
        req(input$weight_kg, input$ftp_watts)
        paste0("Power-to-Weight: ", round(input$ftp_watts / input$weight_kg, 2), " W/kg")
    })
    
    observeEvent(input$frame_a, {
        f_info <- frames %>% filter(frame_name == input$frame_a)
        if (nrow(f_info) == 0) return()
        valid_wheels <- if (isTRUE(first(f_info$is_halo))) "Integrated Halo Wheelset" else wheels_all %>% filter(wheel_class == first(f_info$frame_type)) %>% pull(wheel_name)
        sel <- if (!is.null(input$wheel_a) && input$wheel_a %in% valid_wheels) input$wheel_a else first(valid_wheels)
        updateSelectInput(session, "wheel_a", choices = valid_wheels, selected = sel)
    })
    
    observeEvent(input$frame_b, {
        f_info <- frames %>% filter(frame_name == input$frame_b)
        if (nrow(f_info) == 0) return()
        valid_wheels <- if (isTRUE(first(f_info$is_halo))) "Integrated Halo Wheelset" else wheels_all %>% filter(wheel_class == first(f_info$frame_type)) %>% pull(wheel_name)
        sel <- if (!is.null(input$wheel_b) && input$wheel_b %in% valid_wheels) input$wheel_b else first(valid_wheels)
        updateSelectInput(session, "wheel_b", choices = valid_wheels, selected = sel)
    })
    
    selected_course <- reactive({
        req(input$course_slug)
        courses %>% filter(slug == input$course_slug)
    })
    
    top10_reactive <- reactive({
        req(input$weight_kg, input$ftp_watts)
        stage_val <- if (is.null(input$top10_stage)) 5 else input$top10_stage
        halo_val  <- if (is.null(input$top10_halo)) FALSE else input$top10_halo
        
        get_course_top10_setups(
            course_row   = selected_course(),
            weight_kg    = input$weight_kg,
            ftp_watts    = input$ftp_watts,
            is_race      = input$is_race,
            stage_sel    = stage_val,
            include_halo = halo_val
        )
    })
    
    output$course_summary_ui <- renderUI({
        c_row <- selected_course()
        req(nrow(c_row) > 0)
        best <- top10_reactive() %>% slice_head(n = 1)
        
        tarmac <- round(c_row$tarmac_pct * 100, 1)
        dirt   <- round((c_row$dirt_pct + c_row$gravel_pct + c_row$grass_pct) * 100, 1)
        cobble <- round((c_row$cobbles_pct + c_row$brick_pct + c_row$wood_pct) * 100, 1)
        stage_val <- if (is.null(input$top10_stage)) 5 else input$top10_stage
        
        HTML(paste0(
            "<h5 style='margin-top:0; font-weight:bold;'>", c_row$course_name, "</h5>",
            "<strong>Distance:</strong> ", c_row$distance_km, " km &nbsp;|&nbsp; ",
            "<strong>Elevation Gain:</strong> ", c_row$elevation_m, " m &nbsp;|&nbsp; ",
            "<strong>Surface Mix:</strong> ", tarmac, "% Tarmac, ", dirt, "% Dirt/Gravel, ", cobble, "% Cobbles/Brick/Wood<br/>",
            "<span style='color:#fc6719;'><strong>#1 Fastest Setup (Stage ", stage_val, "):</strong> ",
            best$Frame, " + ", best$Wheelset, " (", best$`Net Saved (sec)`, " sec vs. baseline)</span>"
        ))
    })
    
    results_reactive <- reactive({
        req(input$frame_a, input$wheel_a, input$frame_b, input$wheel_b, input$weight_kg, input$ftp_watts)
        c_row <- selected_course()
        res_a <- evaluate_single_setup(c_row, input$frame_a, input$stage_a, input$wheel_a, input$weight_kg, input$ftp_watts, input$is_race)
        res_b <- evaluate_single_setup(c_row, input$frame_b, input$stage_b, input$wheel_b, input$weight_kg, input$ftp_watts, input$is_race)
        list(a = res_a, b = res_b)
    })
    
    output$winner_banner <- renderUI({
        res <- results_reactive()
        diff_sec <- round(res$a$net_saved_sec - res$b$net_saved_sec, 2)
        if (abs(diff_sec) < 0.05) {
            div(class = "alert alert-secondary", strong("Result: Dead Tie!"), " Both setups finish within 0.05 seconds.")
        } else if (diff_sec > 0) {
            div(class = "alert alert-success", strong(paste0("Winner: Setup A (", input$frame_a, " Stage ", input$stage_a, " + ", input$wheel_a, ")")), paste0(" — Faster than Setup B by ", abs(diff_sec), " seconds!"))
        } else {
            div(class = "alert alert-success", strong(paste0("Winner: Setup B (", input$frame_b, " Stage ", input$stage_b, " + ", input$wheel_b, ")")), paste0(" — Faster than Setup A by ", abs(diff_sec), " seconds!"))
        }
    })
    
    output$comparison_table <- renderTable({
        res  <- results_reactive()
        best <- top10_reactive() %>% slice_head(n = 1)
        
        diff_ab <- round(res$a$net_saved_sec - res$b$net_saved_sec, 2)
        gap_a_to_best <- round(best$net_saved - res$a$net_saved_sec, 2)
        gap_b_to_best <- round(best$net_saved - res$b$net_saved_sec, 2)
        
        tibble(
            Metric = c(
                "Frame & Upgrade Stage",
                "Wheelset",
                "Flat / Aero Gain (sec)",
                "Climbing Gain (sec)",
                "Surface Rolling Penalty (sec)",
                "Net Time Saved vs. Baseline (sec)",
                "Head-to-Head Difference (vs. Other Setup)",
                paste0("Gap Behind #1 Fastest (", best$Frame, " + ", best$Wheelset, ")")
            ),
            `Setup A` = c(
                paste0(input$frame_a, " (Stage ", input$stage_a, ")"),
                input$wheel_a,
                sprintf("%+.2f", res$a$flat_saved_sec),
                sprintf("%+.2f", res$a$climb_saved_sec),
                sprintf("%+.2f", res$a$crr_loss_sec),
                sprintf("%+.2f", res$a$net_saved_sec),
                if_else(diff_ab >= 0, paste0("Fastest (+", sprintf("%.2f", diff_ab), "s faster)"), paste0("-", sprintf("%.2f", abs(diff_ab)), "s slower")),
                if_else(gap_a_to_best <= 0.01, "0.00s (#1 Optimal)", paste0("-", sprintf("%.2f", gap_a_to_best), "s behind #1"))
            ),
            `Setup B` = c(
                paste0(input$frame_b, " (Stage ", input$stage_b, ")"),
                input$wheel_b,
                sprintf("%+.2f", res$b$flat_saved_sec),
                sprintf("%+.2f", res$b$climb_saved_sec),
                sprintf("%+.2f", res$b$crr_loss_sec),
                sprintf("%+.2f", res$b$net_saved_sec),
                if_else(diff_ab <= 0, paste0("Fastest (+", sprintf("%.2f", abs(diff_ab)), "s faster)"), paste0("-", sprintf("%.2f", diff_ab), "s slower")),
                if_else(gap_b_to_best <= 0.01, "0.00s (#1 Optimal)", paste0("-", sprintf("%.2f", gap_b_to_best), "s behind #1"))
            )
        )
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$top10_table <- renderTable({
        top10_reactive() %>%
            select(-net_saved)
    }, striped = TRUE, hover = TRUE, width = "100%")
}

shinyApp(ui = ui, server = server)
