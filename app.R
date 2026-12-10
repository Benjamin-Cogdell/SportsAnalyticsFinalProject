library(shiny)
library(dplyr)
library(plotly)
library(reactable)
library(tabpfn) # TabPFN model for the Predict Players tab (runs Python behind the scenes)
library(readr) # reads the uploaded CSV

# one row per college player (most recent season), built in Final_Modeling.qmd
fr <- readRDS("app_players.rds") |>  # load the player data saved from the modeling file
  mutate(made_mlb    = made_mlb == "yes", # turn "yes"/"no" into TRUE/FALSE
         draft_round = na_if(readr::parse_number(as.character(draft_Round)), 0), # 0 = not drafted
         draft_year  = na_if(draft_year, 0), # 0 draft year -> blank (not drafted)
         Draft_Team  = na_if(Draft_Team, "0"), # "0" team -> blank (not drafted)
         drafted     = !is.na(draft_round), # TRUE if the player has a draft round
         conference  = ifelse(is.na(conference), "Other", conference)) # missing conference -> "Other"

# ---- TabPFN setup for the Predict Players tab ----

# columns that identify a player but aren't predictors (same list as the M3 scripts)
id_cols <- c("playerid", "year", "teamName", "LeagueAbbr", "lastname", "firstname",
             "ht", "borndate", "Place", "hsname", "hsplace", "posit", "class")

# TabPFN compares new players to these training rows; a Mac CPU can handle about 5,000,
# so these are stratified samples of the training data saved in Final_Modeling.qmd
hit_context   <- readRDS("hit_context.rds") # 5,000 training hitter-seasons
pitch_context <- readRDS("pitch_context.rds") # 5,000 training pitcher-seasons

# makes any data frame (training sample or uploaded CSV) match the training data exactly:
# same columns, same column types, same category levels, and no Inf values
prep_upload <- function(df, context) {
  # any column the model expects but the file doesn't have is added as blank (TabPFN handles NA)
  for (col in setdiff(names(context), names(df))) df[[col]] <- NA
  # convert each column to the same type it has in the training data (outcome excluded)
  for (col in setdiff(names(context), "made_mlb")) {
    if (is.numeric(context[[col]]))   df[[col]] <- suppressWarnings(as.numeric(df[[col]])) # numbers stay numbers
    if (is.character(context[[col]])) df[[col]] <- as.character(df[[col]]) # text stays text
    if (is.logical(context[[col]]))   df[[col]] <- as.logical(df[[col]]) # TRUE/FALSE stays TRUE/FALSE
  }
  char_cols <- setdiff(names(select(context, where(is.character))), id_cols) # text predictors (Level, conference, ...)
  df |>
    # text columns become factors with the training categories, so codes match the model
    mutate(across(all_of(char_cols), ~ factor(.x, levels = sort(unique(context[[cur_column()]])))),
           across(where(is.logical), as.integer), # TRUE/FALSE -> 1/0
           across(where(is.numeric), ~ if_else(is.finite(.x), .x, NA_real_))) # Inf (divide by zero) -> NA
}

# "fitting" TabPFN just stores the training sample, so this is quick; done once when the app starts
hit_pfn   <- tab_pfn(made_mlb ~ ., data = prep_upload(hit_context, hit_context) |> select(-any_of(id_cols)))
pitch_pfn <- tab_pfn(made_mlb ~ ., data = prep_upload(pitch_context, pitch_context) |> select(-any_of(id_cols)))

get_col <- function(df, col) if (col %in% names(df)) df[[col]] else NA # a column if the file has it, else blank

ui <- fluidPage( # page layout of the app
  titlePanel("College Baseball: Who Makes the Majors?"), # title at the top
  fluidRow( # one row holding the two filters
    column(4, selectInput("group", "Players", choices = c("All", "Hitter", "Pitcher"))), # dropdown: all, hitters, or pitchers
    # hide the slider on the tabs that don't use it (the full table and the prediction tab)
    column(8, conditionalPanel("input.tab != 'All Players' && input.tab != 'Predict Players'",
                               sliderInput("years", "Last college season", min = min(fr$last_year), # season range slider
                                           max = max(fr$last_year), value = range(fr$last_year), # starts covering every season
                                           sep = "", width = "400px"))) # no comma in years, fixed width
  ),
  tabsetPanel(id = "tab",# the tabs; id lets the slider know which is open
    tabPanel("Debuts by Round",      plotlyOutput("plot1", height = "600px")), # tab 1: debuts by draft round
    tabPanel("Debuts by Position",   plotlyOutput("plot2", height = "600px")), # tab 2: debuts by position
    tabPanel("Debuts by College", # tab 3: top schools
             selectInput("conf", "Conference", # dropdown to pick a conference
                         choices = c("All", sort(unique(fr$conference)))), # every conference, alphabetical
             plotlyOutput("plot3", height = "600px")), # the school chart
    tabPanel("All Players",          reactableOutput("table1")), # tab 4: searchable player table
    tabPanel("Predict Players", # tab 5: upload players and get TabPFN odds
             sidebarLayout(
               sidebarPanel(
                 radioButtons("ptype", "Player type", c("Hitter", "Pitcher"), inline = TRUE), # which model to use
                 fileInput("upload", "Upload a CSV of players", accept = ".csv"), # players to predict
                 downloadButton("dl_example", "Download example CSV"), # a file in the right format to start from
                 br(), br(), # space between the buttons
                 downloadButton("dl_preds", "Download predictions") # save the results
               ),
               mainPanel(plotlyOutput("pred_plot", height = "400px"), # bar chart of each player's odds
                         reactableOutput("pred_table")) # table of each player's odds
             ))
  )
)

server <- function(input, output, session) { # the app's logic: reacts to the inputs

  # data limited to the player group and seasons chosen
  filtered <- reactive({ # re-runs whenever a filter changes
    fr |>
      filter(input$group == "All" | group == input$group, # keep the chosen player group
             last_year >= input$years[1], last_year <= input$years[2]) # keep seasons inside the slider range
  })

  # Insight 1: MLB debuts by draft round (drafted players only)
  output$plot1 <- renderPlotly({ # draws chart 1
    d1 <- filtered() |>
      filter(drafted, draft_year >= last_year, draft_round <= 40) |> # drafted from college, modern rounds only
      mutate(made_mlb = ifelse(made_mlb, "Debuted", "No debut")) |> # readable labels for the legend
      count(draft_round, made_mlb) # players per round, split by debut

    plot_ly(d1, x = ~draft_round, y = ~n, color = ~made_mlb, type = "bar") |> # bar chart, colored by debut
      layout(barmode = "stack", # stack debuted on top of no debut
             xaxis = list(title = "Draft round", dtick = 1), yaxis = list(title = "Players")) # axis titles, every round labeled
  })

  # Insight 2: MLB debuts by position (all players, split into debuted and not)
  output$plot2 <- renderPlotly({ # draws chart 2
    d2 <- filtered() |>
      mutate(made_mlb = ifelse(made_mlb, "Debuted", "No debut")) |> # readable labels for the legend
      count(position, made_mlb) # players per position, split by debut

    plot_ly(d2, x = ~reorder(position, -n, sum), y = ~n, # positions sorted from most to fewest players
            color = ~made_mlb, type = "bar") |> # colored by debut
      layout(barmode = "stack", # stacked bars
             xaxis = list(title = "Position"), yaxis = list(title = "Players")) # axis titles
  })

  # Insight 3: schools with the most MLB debuts
  output$plot3 <- renderPlotly({ # draws chart 3
    top_schools <- filtered() |>
      filter(made_mlb, input$conf == "All" | conference == input$conf) |> # MLB players in the chosen conference
      count(school, sort = TRUE) |> # debuts per school, most first
      slice_head(n = 15) |> # keep the top 15 schools
      pull(school) # just the school names

    d3 <- filtered() |>
      filter(school %in% top_schools) |> # every player from those 15 schools
      mutate(made_mlb = ifelse(made_mlb, "Debuted", "No debut")) |> # readable labels for the legend
      count(school, made_mlb) |> # players per school, split by debut
      mutate(school = reorder(school, n * (made_mlb == "Debuted"), sum)) # sort schools by number of debuts

    plot_ly(d3, x = ~n, y = ~school, color = ~made_mlb, # horizontal bars, one per school
            type = "bar", orientation = "h") |>
      layout(barmode = "stack", # stacked bars
             xaxis = list(title = "Players"), yaxis = list(title = "")) # axis titles (school names need none)
  })

  # Reactable: searchable table of every player (assignment requires one reactable)
  output$table1 <- renderReactable({ # draws the table
    d6 <- fr |>
      filter(input$group == "All" | group == input$group) |> # keep the chosen player group
      select(name, group, school, Level, conference, position, last_year, # columns to show, in order
             draft_year, draft_round, Draft_Team, made_mlb, debut_year)

    reactable(d6, searchable = TRUE, filterable = TRUE, defaultPageSize = 15, # search box, column filters, 15 rows a page
              columns = list( # display names for each column
                name        = colDef(name = "Player"),
                group       = colDef(name = "Type"), # hitter or pitcher
                school      = colDef(name = "School", minWidth = 180), # wider so long names fit
                Level       = colDef(name = "Level"), # D1, D2, JUCO, etc.
                conference  = colDef(name = "Conference", minWidth = 180), # wider so long names fit
                position    = colDef(name = "Pos"),
                last_year   = colDef(name = "Last Season"), # last college season
                draft_year  = colDef(name = "Draft Year"), # blank if not drafted
                draft_round = colDef(name = "Round"), # blank if not drafted
                Draft_Team  = colDef(name = "Drafted By"), # blank if not drafted
                made_mlb    = colDef(name = "Made MLB", cell = function(value) ifelse(value, "Yes", "No")),   # show Yes/No instead of TRUE/FALSE
                debut_year  = colDef(name = "MLB Debut") # blank if never debuted
              ))
  })

  # Predict Players: runs TabPFN on every player in the uploaded CSV
  preds <- reactive({ # re-runs when a new file is uploaded or the player type changes
    req(input$upload) # wait until a file has been uploaded
    df <- read_csv(input$upload$datapath, show_col_types = FALSE) # the uploaded players
    model   <- if (input$ptype == "Hitter") hit_pfn else pitch_pfn # pick the hitter or pitcher model
    context <- if (input$ptype == "Hitter") hit_context else pitch_context # and its matching training sample

    # prediction takes a few seconds on a laptop, so show a progress bar while it runs
    withProgress(message = "Running TabPFN...", {
      probs <- augment(model, prep_upload(df, context) |> select(-any_of(id_cols)))$.pred_yes # chance of reaching the MLB
    })

    # one row per uploaded player; columns the file doesn't have are left blank
    tibble(player = if (all(c("firstname", "lastname") %in% names(df)))
                      paste(df$firstname, df$lastname) else paste("Player", seq_len(nrow(df))), # name, or "Player 1", "Player 2"...
           school = get_col(df, "teamName"),
           level  = get_col(df, "Level"),
           season = get_col(df, "year"),
           prob   = probs, # predicted chance of reaching the MLB
           actual = get_col(df, "made_mlb")) # real outcome, if the file includes it
  })

  # bar chart of each player's odds, highest at the top
  output$pred_plot <- renderPlotly({
    d <- preds() |> mutate(player = reorder(player, prob)) # sort players by their odds
    plot_ly(d, x = ~prob, y = ~player, type = "bar", orientation = "h", # one horizontal bar per player
            text = ~paste0(round(100 * prob, 1), "%"), textposition = "outside") |> # percentage label on each bar
      layout(xaxis = list(title = "Chance of reaching the MLB", tickformat = ".0%"), # x-axis as percentages
             yaxis = list(title = ""))
  })

  # table of predictions, highest odds first
  output$pred_table <- renderReactable({
    reactable(preds(), defaultSorted = list(prob = "desc"),
              columns = list(player = colDef(name = "Player"),
                             school = colDef(name = "School"),
                             level  = colDef(name = "Level"),
                             season = colDef(name = "Season"),
                             prob   = colDef(name = "MLB Chance", format = colFormat(percent = TRUE, digits = 1)), # shown as a percent
                             actual = colDef(name = "Actually Made MLB"))) # blank for made-up players
  })

  # download an example CSV (real test-set players) in the format the model expects
  output$dl_example <- downloadHandler(
    filename = function() if (input$ptype == "Hitter") "example_hitters.csv" else "example_pitchers.csv",
    content  = function(file) file.copy(if (input$ptype == "Hitter") "example_hitters.csv" else "example_pitchers.csv", file))

  # download the predictions shown in the table
  output$dl_preds <- downloadHandler(
    filename = function() "mlb_predictions.csv",
    content  = function(file) write_csv(preds(), file))
}

shinyApp(ui, server) # runs the app