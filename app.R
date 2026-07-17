.libPaths('C:/R/Library/4.5.3')
library(shiny)
library(dplyr)
library(tidyr)
library(DT)
library(xml2)
library(rvest)

# how much will penalty be if top 8 player in owgr is picked
penalty_for_top_8 <- 8

# table with top 8 players in owgr (output from `output_field_owgr.R`)
# column names are rank and player
owgr_file <- 'owgr.csv'

# file of picks, 5 columns (participant and 4 picks), no column names
picks_file <- 'picks.csv'

# website where leaderboard is scraped
leaderboard_url <- 'https://www.espn.com/golf/leaderboard'

# example leaderboard can be read in if code wants to be
# worked on while tournament is not going on
example_leaderboard <- 'example_leaderboard.csv'
read_example_leaderboard <- FALSE

source('leaderboard_functions.R')

owgr <- read.csv(owgr_file) %>% 
  mutate(Penalty = penalty_for_top_8)

# read in participant picks and make long on 4 picks
picks <-  as.data.frame(
  read.csv(picks_file, header = FALSE,
           col.names = c('Participant','Pick1',
                         'Pick2','Pick3','Pick4'))) %>% 
  pivot_longer(cols = paste0('Pick', 1:4), 
               names_to = 'pick_number', 
               values_to = 'player') 

# number of participants, used for length of table output 
n_participants <- length(unique(picks$Participant))

# join owgr with penalties to picks 
# determine which participants have a penalty
penalty <- left_join(picks, owgr, by = 'player') %>% 
  filter(Penalty == penalty_for_top_8) %>% 
  select(Participant, Penalty)

# make sure no more than 1 of the players with a penalty 
# are selected by a participant. Shoot an error if there 
# is more than 1 (against the rules)
penalty_check <- penalty %>% 
  count(Participant) %>% 
  filter(n > 1)

if (nrow(penalty_check) > 0) {
  stop(paste0('More than 1 of the top 8 selected for ', 
              penalty_check$Participant))
}

##### leaderboard
if (read_example_leaderboard) {
  leaderboard_scrape <- read.csv(example_leaderboard)
  
} else {
  
  leaderboard_scrape <- read_html(leaderboard_url) %>% 
    html_nodes('table') %>%
    html_table(fill = T)
  
  # catch if there is a playoff table prior to leaderboard
  if (length(leaderboard_scrape) == 2) {
    leaderboard_scrape <- leaderboard_scrape[[2]]
  } else {
    leaderboard_scrape <- leaderboard_scrape[[1]]
  }
}

# leaderboard processing
tourney_leaderboard <- leaderboard_scrape %>% 
  select(position = POS, player = PLAYER, 
         score = SCORE, total = TOT) %>% 
  # replace Nordic letters
  mutate(player = to_plain(player)) %>% 
  # Drop rows indicating cut line
  filter(!grepl('Projected Cut', player) | 
           !grepl('The following players failed', player)) %>% 
  mutate(
    row = row_number(),
    # identify where the scores change
    tie_split = ifelse(total == lag(total), FALSE, TRUE),
    place = 
      case_when(
        position %in% c('1', 'T1') ~ 1,
        # where score change occurs, set equal to row number
        tie_split ~ row,
        # if WD, set to one more than the last place player
        score == 'WD' ~ max(which(score != 'WD')) + 1
      )
  ) %>% 
  fill(place) %>% 
  select(player, place)

akron_bros_leaderboard <- 
  # join picks to the tourney leaderboard
  left_join(picks, tourney_leaderboard, by = 'player') %>% 
  # make wide on player and place on tourney leaderboard
  pivot_wider(names_from = 'pick_number', 
              values_from = c('player', 'place')) %>% 
  # join penalty and fill NA will zero
  left_join(penalty, by = 'Participant') %>% 
  mutate(Penalty = replace_na(Penalty, 0)) %>% 
  # order and rename columns
  select(Participant, 
         Pick1 = player_Pick1, Score1 = place_Pick1,
         Pick2 = player_Pick2, Score2 = place_Pick2,
         Pick3 = player_Pick3, Score3 = place_Pick3,
         Pick4 = player_Pick4, Score4 = place_Pick4,
         Penalty) %>%
  # calculate total participant score
  mutate(Total_Score = Score1 + Score2 + Score3 + Score4 + Penalty) %>% 
  arrange(Total_Score)
  

# user interface elements and layout
ui <- fluidPage(
  titlePanel('Akron Bros Leaderboard'),
    
    div(mainPanel(
      div(DTOutput('leaderboard'),
          style = 'font-size: 10px')
        ), #' End of `mainPanel`
      style = 'width:500px;'
    ) 
  
  # ) #' End of `sidebarLayout`
) #' End of `TitlePanel` 

# server-side computations
server <- function(input, output) {
  
  # output akron bros leaderboard
  output$leaderboard <- renderDT(
    akron_bros_leaderboard,
    rownames = FALSE,
    options = list(pageLength = n_participants)
  )
}

# run it all
shinyApp(ui = ui, server = server)