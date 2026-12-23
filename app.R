install.packages(c("plotly", "DT"))

library(shiny)
library(bslib)
library(dplyr)
library(tidyr)
library(ggplot2)
library(plotly)
library(DT)

dat <- readRDS("data/pax_youth.rds")

# Choices for the Explore tab: label shown to user = column name in data
metric_choices <- c("Daily activity (MIMS)" = "mims",
                    "Sleep-wear hours"      = "sleep_hrs",
                    "Wake-wear hours"       = "wake_hrs",
                    "Non-wear hours"        = "nonwear_hrs")
group_choices  <- c("Age group"      = "age_group",
                    "Sex"            = "sex",
                    "Race/ethnicity" = "race_eth",
                    "Income-to-poverty ratio" = "income",
                    "Day type"       = "day_type")

ui <- page_navbar(
  title = "Youth 24-Hour Movement Explorer",
  theme = bs_theme(bootswatch = "flatly"),
  
  sidebar = sidebar(
    checkboxGroupInput("age_group", "Age group",
                       choices = levels(dat$age_group), selected = levels(dat$age_group)),
    checkboxGroupInput("sex", "Sex",
                       choices = levels(dat$sex), selected = levels(dat$sex)),
    selectInput("race_eth", "Race/ethnicity",
                choices = levels(dat$race_eth), selected = levels(dat$race_eth),
                multiple = TRUE),
    checkboxGroupInput("day_type", "Day type",
                       choices = levels(dat$day_type), selected = levels(dat$day_type))
  ),
  
  # ---- Overview ----
  nav_panel("Overview",
            layout_column_wrap(width = 1/4, fill = FALSE,
                               value_box(title = "Participants",       value = textOutput("vb_n")),
                               value_box(title = "Person-days",        value = textOutput("vb_days")),
                               value_box(title = "Mean sleep (hours/day)", value = textOutput("vb_sleep")),
                               value_box(title = "Mean daily MIMS",    value = textOutput("vb_mims"))
            ),
            card(
              card_header("Average 24-hour day by age group"),
              plotlyOutput("time_use_plot")
            )
  ),
  
  # ---- Explore ----
  nav_panel("Explore",
            layout_columns(col_widths = c(3, 9),
                           card(
                             selectInput("metric", "Measure", choices = metric_choices),
                             selectInput("group",  "Compare by", choices = group_choices),
                             downloadButton("download_summary", "Download summary (CSV)")
                           ),
                           card(
                             card_header(textOutput("explore_title")),
                             plotOutput("explore_plot")
                           )
            ),
            card(card_header("Summary table"), DTOutput("summary_table"))
  ),
  
  nav_panel("Data quality",
            layout_columns(col_widths = c(3, 9),
                           card(
                             card_header("Inclusion rules"),
                             sliderInput("min_wake", "Minimum valid wake-wear minutes per day",
                                         min = 0, max = 900, value = 600, step = 30),
                             sliderInput("min_days", "Minimum valid days per participant",
                                         min = 1, max = 7, value = 4, step = 1),
                             helpText("These rules apply to every tab in the app.")
                           ),
                           card(
                             card_header("Effect on the analytic sample"),
                             layout_column_wrap(width = 1/2, fill = FALSE,
                                                value_box(title = "Participants kept", value = textOutput("dq_participants")),
                                                value_box(title = "Person-days kept",  value = textOutput("dq_days"))
                             ),
                             tableOutput("dq_table")
                           )
            ),
            card(card_header("Distribution of valid wake-wear time"), plotOutput("dq_hist"))
  ),
  nav_panel("About",
            card(
              card_header("About this app"),
              markdown("
**What it shows.** Daily 24-hour movement behaviors (sleep, wake wear, non-wear) and total activity (MIMS) for U.S. children and adolescents aged 3–19, from wrist-worn accelerometers.

**Data.** NHANES 2013–2014 Physical Activity Monitor day-summary file ([PAXDAY_H](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2013/DataFiles/PAXDAY_H.htm)) linked to demographics ([DEMO_H](https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2013/DataFiles/DEMO_H.htm)). Public data from the CDC National Center for Health Statistics.

**Processing.** Only full 24-hour days are kept, which drops the partial first and last wear days. Sleep, wake-wear and non-wear minutes come from the NCHS classification algorithm. Wear-time inclusion rules are applied live on the Data quality tab.

**Limitations.** Estimates are unweighted person-day means, so they describe this sample, not the U.S. population. A single wake-wear cutoff is not equally strict across age groups. MIMS units are not directly comparable to activity counts from other devices.

**Built by** Oluwafemi Ayoola, PhD Candidate in Community Health & Preventive Medicine, University of Illinois Urbana-Champaign. Built with R, Shiny, bslib, dplyr, ggplot2, plotly and DT.
    ")
            )
  )
)

server <- function(input, output, session) {
  
  selected <- reactive({
    req(input$age_group, input$sex, input$race_eth, input$day_type)
    dat |>
      filter(age_group %in% input$age_group,
             sex       %in% input$sex,
             race_eth  %in% input$race_eth,
             day_type  %in% input$day_type)
  })

  # Wear-time rules applied on top of the sidebar filters.
  # Named filtered() so every Overview and Explore output picks up the rules automatically.
  filtered <- reactive({
    selected() |>
      filter(wake_min >= input$min_wake) |>      # rule 1: enough wake-wear time that day
      group_by(SEQN) |>
      filter(n() >= input$min_days) |>           # rule 2: enough valid days per child
      ungroup()
  })
  
  # ---- Data quality outputs ----
  output$dq_participants <- renderText(format(n_distinct(filtered()$SEQN), big.mark = ","))
  output$dq_days         <- renderText(format(nrow(filtered()), big.mark = ","))
  
  output$dq_table <- renderTable({
    before <- selected()
    after  <- filtered()
    out <- data.frame(
      Stage         = c("Before rules", "After rules"),
      Participants  = c(n_distinct(before$SEQN), n_distinct(after$SEQN)),
      `Person-days` = c(nrow(before), nrow(after)),
      check.names = FALSE
    )
    out$`% of participants kept` <- sprintf("%.1f%%", 100 * out$Participants / out$Participants[1])
    out
  }, digits = 0)
  
  output$dq_hist <- renderPlot({
    ggplot(selected(), aes(x = wake_min)) +
      geom_histogram(binwidth = 30, fill = "#3B5BA5", colour = "white") +
      geom_vline(xintercept = input$min_wake, colour = "#D7263D",
                 linewidth = 1, linetype = "dashed") +
      labs(x = "Valid wake-wear minutes in the day", y = "Person-days",
           subtitle = "Dashed line = current minimum. Days to the left are excluded.") +
      theme_minimal(base_size = 14)
  })
  
  
  # ---- Overview: value boxes ----
  output$vb_n     <- renderText(format(n_distinct(filtered()$SEQN), big.mark = ","))
  output$vb_days  <- renderText(format(nrow(filtered()), big.mark = ","))
  output$vb_sleep <- renderText(sprintf("%.1f", mean(filtered()$sleep_hrs, na.rm = TRUE)))
  output$vb_mims  <- renderText(format(round(mean(filtered()$mims, na.rm = TRUE)), big.mark = ","))
  
  # ---- Overview: stacked bar of the 24-hour day ----
  output$time_use_plot <- renderPlotly({
    plot_data <- filtered() |>
      group_by(age_group) |>
      summarise(Sleep        = mean(sleep_hrs,   na.rm = TRUE),
                `Wake wear`  = mean(wake_hrs,    na.rm = TRUE),
                `Non-wear`   = mean(nonwear_hrs, na.rm = TRUE),
                Unclassified = mean(unknown_hrs, na.rm = TRUE),
                .groups = "drop") |>
      pivot_longer(-age_group, names_to = "behavior", values_to = "hours") |>
      mutate(behavior = factor(behavior,
                               levels = c("Sleep", "Wake wear", "Non-wear", "Unclassified")))
    
    plot_ly(plot_data, x = ~age_group, y = ~hours, color = ~behavior,
            colors = c("#3B5BA5", "#F2A541", "#B0B0B0", "#DDDDDD"),
            type = "bar",
            hovertemplate = "%{y:.1f} h<extra>%{fullData.name}</extra>") |>
      layout(barmode = "stack",
             xaxis = list(title = "Age group"),
             yaxis = list(title = "Mean hours per day"),
             legend = list(orientation = "h", y = -0.2))
  })
  
  # ---- Explore ----
  metric_label <- reactive(names(metric_choices)[metric_choices == input$metric])
  group_label  <- reactive(names(group_choices)[group_choices == input$group])
  
  output$explore_title <- renderText(paste(metric_label(), "by", tolower(group_label())))
  
  output$explore_plot <- renderPlot({
    ggplot(filtered(), aes(x = .data[[input$group]], y = .data[[input$metric]],
                           fill = .data[[input$group]])) +
      geom_boxplot(outlier.alpha = 0.2, show.legend = FALSE) +
      coord_flip() +
      labs(x = NULL, y = metric_label()) +
      theme_minimal(base_size = 14)
  })
  
  summary_data <- reactive({
    filtered() |>
      group_by(group = .data[[input$group]]) |>
      summarise(participants = n_distinct(SEQN),
                person_days  = n(),
                mean = round(mean(.data[[input$metric]], na.rm = TRUE), 2),
                sd   = round(sd(.data[[input$metric]],   na.rm = TRUE), 2),
                .groups = "drop") |>
      rename(!!group_label() := group)
  })
  
  output$summary_table <- renderDT(
    datatable(summary_data(), rownames = FALSE, options = list(dom = "t"))
  )
  
  output$download_summary <- downloadHandler(
    filename = function() paste0("summary_", input$metric, "_by_", input$group, ".csv"),
    content  = function(file) write.csv(summary_data(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)