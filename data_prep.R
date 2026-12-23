library(haven)
library(dplyr)
library(forcats)
library(shiny)
library(bslib)

base <- "https://wwwn.cdc.gov/Nchs/Data/Nhanes/Public/2013/DataFiles/"
get_xpt <- function(file) {
  tmp <- tempfile(fileext = ".xpt")
  download.file(paste0(base, file, ".xpt"), tmp, mode = "wb")
  read_xpt(tmp)
}

pax  <- get_xpt("PAXDAY_H")
demo <- get_xpt("DEMO_H") |>
  select(SEQN, RIDAGEYR, RIAGENDR, RIDRETH3, INDFMPIR,
         WTMEC2YR, SDMVPSU, SDMVSTRA)


# (download block from the guide goes here: base, get_xpt(), pax, demo)

dat <- pax |>
  # 1. Keep only full 24-hour days (drops the partial first and last wear days)
  filter(PAXTMD == 1440) |>
  # 2. Add demographics, keep ages 3-19
  left_join(demo, by = "SEQN") |>
  filter(RIDAGEYR >= 3, RIDAGEYR <= 19) |>
  # 3. Recode to labelled factors (codes from the DEMO_H / PAXDAY_H codebooks)
  mutate(
    sex = factor(RIAGENDR, levels = 1:2, labels = c("Male", "Female")),
    race_eth = factor(RIDRETH3,
                      levels = c(1, 2, 3, 4, 6, 7),
                      labels = c("Mexican American", "Other Hispanic", "Non-Hispanic White",
                                 "Non-Hispanic Black", "Non-Hispanic Asian", "Other/Multiracial")),
    age_group = cut(RIDAGEYR, breaks = c(2, 5, 11, 19),
                    labels = c("3-5", "6-11", "12-19")),
    income = cut(INDFMPIR, breaks = c(-Inf, 1, 2, 4, Inf), right = FALSE,
                 labels = c("Below poverty (<1.0)", "1.0-1.99", "2.0-3.99", "4.0+")),
    income = fct_na_value_to_level(income, level = "Missing"),
    day_type = factor(if_else(PAXDAYWD %in% c(1, 7), "Weekend", "Weekday"),
                      levels = c("Weekday", "Weekend")),
    # 4. Derived daily measures (hours from valid minutes)
    sleep_hrs   = PAXSWMD / 60,
    wake_hrs    = PAXWWMD / 60,
    nonwear_hrs = PAXNWMD / 60,
    unknown_hrs = PAXUMD / 60
  ) |>
  # Keep tidy names; wear-time rules are applied later in the app, not here
  select(SEQN, day = PAXDAYD, day_of_week = PAXDAYWD, day_type,
         age = RIDAGEYR, age_group, sex, race_eth, income, pir = INDFMPIR,
         sleep_hrs, wake_hrs, nonwear_hrs, unknown_hrs,
         wake_min = PAXWWMD, valid_min = PAXVMD, mims = PAXMTSD,
         qc_flags = PAXQFD, WTMEC2YR, SDMVPSU, SDMVSTRA)

# 5. Sanity checks: write these numbers down for your resume line
nrow(dat)               # person-days
n_distinct(dat$SEQN)    # participants
count(dat, age_group)
count(dat, day_type)
summary(dat$sleep_hrs + dat$wake_hrs + dat$nonwear_hrs + dat$unknown_hrs)  # should be <= 24

# 6. Save
dir.create("data", showWarnings = FALSE)
saveRDS(dat, "data/pax_youth.rds")



#APP SKELETON

# Load the cleaned data once, when the app starts
dat <- readRDS("data/pax_youth.rds")

ui <- page_navbar(
  title = "Youth 24-Hour Movement Explorer",
  theme = bs_theme(bootswatch = "flatly"),
  
  # Sidebar filters, shared by every tab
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
  
  nav_panel("Overview",
            # Temporary check that the filters work; Day 3 replaces this with value boxes and a chart
            card(
              card_header("Filter check"),
              textOutput("n_text"),
              tableOutput("preview")
            )
  ),
  nav_panel("Explore", p("Coming on Day 3")),
  nav_panel("Data quality", p("Coming on Day 4")),
  nav_panel("About", p("Coming on Day 5"))
)

server <- function(input, output, session) {
  
  # One reactive that applies all sidebar filters; every output reuses it
  filtered <- reactive({
    req(input$age_group, input$sex, input$race_eth, input$day_type)
    dat |>
      filter(
        age_group %in% input$age_group,
        sex       %in% input$sex,
        race_eth  %in% input$race_eth,
        day_type  %in% input$day_type
      )
  })
  
  output$n_text <- renderText({
    d <- filtered()
    paste0(format(n_distinct(d$SEQN), big.mark = ","), " participants, ",
           format(nrow(d), big.mark = ","), " person-days selected")
  })
  
  output$preview <- renderTable({
    filtered() |>
      select(SEQN, age, sex, age_group, day_type, sleep_hrs, wake_hrs, mims) |>
      head(10)
  })
}

shinyApp(ui, server)
