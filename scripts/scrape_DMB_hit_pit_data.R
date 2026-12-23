library(rvest)
library(tidyverse)

adjust_report_colnames <- function(df,n=2){
  colnames(df)<-as.vector(df[n,]) |> unlist()
  df <- df[-c(1:n),]
  return(df)
}

# hitters


create_hitters <- function(file_name = 'html/Batter_Profiles2.html'){
  library(rvest)
  library(tidyverse)
  adjust_report_colnames <- function(df,n=2){
    colnames(df)<-as.vector(df[n,]) |> unlist()
    df <- df[-c(1:n),]
    return(df)
  }
  hit_tables <- read_html(file_name) %>% html_elements("table") %>% html_table()
  hit <- adjust_report_colnames(hit_tables[[1]],2)
  hit <- hit |> select(-Team) |> rename(SLG = SPC)
  hit2 <- adjust_report_colnames(hit_tables[[2]],2)
  hit <- cbind(hit,hit2 |> select(PA,OPS,RC27))
  hitL <- adjust_report_colnames(hit_tables[[4]],3)
  hitL <- hitL |> select(AVG,OBP,SPC,OPS) |> rename(SLG = SPC)
  colnames(hitL) = paste0(tolower(colnames(hitL)),'L')
  hit <- cbind(hit,hitL)
  hitR <- adjust_report_colnames(hit_tables[[5]],3)
  hitR <- hitR |> select(AVG,OBP,SPC,OPS) |> rename(SLG = SPC)
  colnames(hitR) = paste0(tolower(colnames(hitR)),'R')
  hit <- cbind(hit,hitR)
  ratings <- hit_tables[[6]]
  ratings[3,7] = 'PWL'
  ratings[3,9] = 'PWR'
  ratings <- adjust_report_colnames(ratings,3) |> select(HTyp,PWL,PWR:Clutch)
  field = adjust_report_colnames(hit_tables[[7]],3)
  field[field=="&nbsp"]<-""
  field$pos_elig=""
  for (i in 1:nrow(field)){
    v=c()
    for (j in 5:12){
      if (field[i,j]!=""){v=c(v,j-3)}
    }
    field$pos_elig[i]=paste(v,collapse="")
  }
  field <- field[,5:ncol(field)]
  
  hitters <- cbind(hit,field)
  hitters <- hitters |> select(Name,P,Age,PA,AB,AVG,OBP,SLG,OPS,RC27,everything())
  hitters <- hitters %>%
    mutate(across(everything(), ~ str_replace_all(.x, "&nbsp", '')))
  hitters <- hitters %>% mutate(across(4:30, as.numeric))
  hitters <- hitters %>%
    mutate(across(c(AVG:OPS,avgL:opsR), ~ .x * 1000))
  hitters <- hitters |> rename(Pos = P, all_pos = pos_elig)
  return(hitters)
}



create_pitchers <- function(file_name = 'html/Pitcher_Profiles2.html'){
  library(rvest)
  library(tidyverse)
  adjust_report_colnames <- function(df,n=2){
    colnames(df)<-as.vector(df[n,]) |> unlist()
    df <- df[-c(1:n),]
    return(df)
  }
  pit_tables <- read_html(file_name) %>% html_elements("table") %>% html_table()
  pit <-adjust_report_colnames(pit_tables[[1]],2)
  pit <- pit |> select(-Team)
  pit2 <- adjust_report_colnames(pit_tables[[2]],2) |> select(WHIP,`HR/9`) |> rename(HR9 = `HR/9`)
  pit <- cbind(pit,pit2)
  pit3 <- adjust_report_colnames(pit_tables[[3]],2)
  pit <- cbind(pit,pit3 |> select(OPS,RC27))
  
  pitL <- adjust_report_colnames(pit_tables[[4]],3)
  pitL <- pitL |> select(AVG,OBP,SPC,OPS) |> rename(SLG = SPC)
  colnames(pitL) = paste0(tolower(colnames(pitL)),'L')
  pit <- cbind(pit,pitL)
  pitR <- adjust_report_colnames(pit_tables[[5]],3)
  pitR <- pitR |> select(AVG,OBP,SPC,OPS) |> rename(SLG = SPC)
  colnames(pitR) = paste0(tolower(colnames(pitR)),'R')
  pit <- cbind(pit,pitR)

  ratings <- adjust_report_colnames(pit_tables[[6]],3)
  
  ratings <- ratings |> select(St,Rel,Hld,`GB%`,Fld,Jam) |> rename(GBpct = `GB%`)
  
  pitchers <- cbind(pit, ratings)
  
  pitchers <- pitchers %>% mutate(across(Age:opsR, as.numeric))
  pitchers <- pitchers %>%
    mutate(across(c(OPS,avgL:opsR), ~ .x * 1000))
  pitchers <- pitchers |> mutate(Kpct = round(K/BF*100,1),
                                 BBpct = round(BB/BF*100,1)
                                 )
  
  pitchers <- pitchers |> select(Name,P,St,Rel,G,GS,BF,ERA,WHIP,RC27,avgL:opsR,Kpct,BBpct,HR9,everything())
  
  return(pitchers)
}

hit <- create_hitters('html/Batter_Profiles2.html')
write.csv(hit,file='csv/hitters.csv',row.names = F)
#save(hit_draft, file = 'rdata/hit_draft.rda')

pit <- create_pitchers()
write.csv(pit,file='csv/pitchers.csv',row.names = F)
#save(pit_draft, file = 'rdata/pit_draft.rda')







### creating draft board from .html draft reports in DMB (used in 2026)
draft_round <- function(file){
  url <- paste0('html/',file)
  d1 <- (read_html(url) %>% html_elements("table") %>% html_table())[[1]]
  colnames(d1) = c('round','pick','orig_team','dummy', 'current_team', 'player','overall')
  d1 <- d1[3:nrow(d1),] |> select(-dummy)
  for (i in 1:nrow(d1)){
    if (d1$current_team[i] == "&nbsp"){
      d1$current_team[i] = d1$orig_team[i]}
  }
  d1$player = ''
  d1$round = as.integer(d1$round)
  d1$pick = as.integer(d1$pick)
  d1$overall = as.integer(d1$overall)
  return(d1)
}

create_draft <- function(){
  d1 <- draft_round('Player_draft1.html')
  d2 <- draft_round('Player_draft2.html')
  d2$round <- d2$round+1
  d2$overall <- d2$overall+24
  d3 <- draft_round('Player_draft3.html')
  d3$round = d3$round + 2
  d3$overall = d3$overall + 48
  draft <- rbind(d1,d2,d3)
  
  ## formatting for interactive draft central table
  pick_id = c()
  for (i in 1:nrow(draft)){
    pick_id = c(pick_id,paste0(as.character(draft$round[i]),
                               ifelse(draft$pick[i] < 10,".0","."),
                               as.character(draft$pick[i])
    )
    )
  }
  draft$pick_id = pick_id
  
  draft <- draft |> select(pick_id, orig_team, current_team, player, overall)
  colnames(draft) <- c('pick','orig_team','current_team','player','overall')
  
  return(draft)
}


### creating draft board from master csv file (used in 2027)

d27 <- read.csv('csv/draft27.csv')

teams <- sort(unique(d27$orig_team))

#for (i in 1:nrow(d27)){
#  if (!d27$current_team[i] %in% teams){
#    d27$current_team[i] = d27$orig_team[i]
#  }
#}
d27$Player[which(is.na(d27$Player))] <- ''
d27$Overall = 1:nrow(d27)
rosters <- read.csv('data_prep/RJMLteaminfo.csv')
d27 <- left_join(d27,rosters |> select(Team,Full_team),by = c('current_team'='Team'))
d27 <- d27 |> select(Pick,orig_team,current_team,Full_team,Player,Overall)
colnames(d27) <- c('Pick','orig_team','TM','Team','Player','Overall')
#write.csv(d27,file='data_prep/draft.csv',row.names = F)
