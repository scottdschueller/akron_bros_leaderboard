.libPaths('C:/R/Library/4.5.3')
library(rvest)
library(dplyr)

output_field_to_picks <- FALSE
output_owgr_to_picks <- FALSE
output_owgr_to_leaderboard <- TRUE

picks_path <- file.path('H:', 'My Drive', 'golf_pools', 'pick_app')
leaderboard_path <- ''

lboard_url <- 'https://www.easyofficepools.com/masters-field-listed-by-world-ranking-and-odds-to-win/' #'https://www.espn.com/golf/leaderboard'
owgr_url <- 'https://www.espn.com/golf/rankings'

tbl_find <- function(url, x) {
  tbl_find <- as.data.frame(html_table(html_nodes(read_html(url), 'table'), 
                                       fill = T)[x])
}

if (output_owgr_to_picks | output_owgr_to_leaderboard) {
  
  owgr <- tbl_find(owgr_url) %>% 
    select(rank = RK, player = NAME) %>% 
    filter(rank <= 8)
}


if (output_field_to_picks) {
  
  field <- tbl_find(lboard_url) %>% 
    select(name = PLAYER)
  
  write.csv(field, file = file.path(picks_path, 'field.csv'),
            row.names = FALSE)  
}

if (output_owgr_to_picks) {
  write.csv(owgr, file = 'owgr.csv', row.names = FALSE) 
}

if (output_owgr_to_leaderboard) {
  write.csv(owgr, file = 'owgr.csv', row.names = FALSE)  
}
