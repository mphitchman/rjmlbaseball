### Season Schedule by Series
### Needs doing once for the season
### Uses custom DMB report 'League_schedule_website'

library(tidyverse)
library(rvest)
adjust_report_colnames <- function(df,n=2){
  colnames(df)<-as.vector(df[n,]) |> unlist()
  df <- df[-c(1:n),]
  return(df)
}

sched_filepath = "data_prep/League_schedule_website.html"
df = adjust_report_colnames((read_html(sched_filepath) %>% 
                               html_elements("table")%>% 
                               html_table())[[1]])
df$H <- toupper(df$H)
df$A <- toupper(df$A)
df$Date_raw <- as.Date(df$Date, format = "%m/%d/%Y")
df$Month <- format(df$Date_raw, "%b")

sched <- df |> select(Month, Date_raw,H,A) |> rename(Date = Date_raw)


team_series <- function(tm = 'VAN'){
  df_home <- sched |> 
    filter(H == tm) |> 
    rename(Opp = A,
           Team = H) |> 
    mutate(H_A = '')
  df_away <- sched |> 
    filter(A == tm) |> 
    rename(Opp = H,
           Team = A) |> 
    mutate(H_A = '@')
  df <- rbind(df_home,df_away) |> 
    arrange(Date) |> 
    select(Date,Team,Month,H_A,Opp) |> 
    unite('Opp',H_A:Opp,sep="")
  return(unique(df|>select(-Date)))
}


team_series()
league_series <- function(){
  teamdf <- read.csv('data_prep/RJMLteaminfo.csv')
  teams <- teamdf |> pull(Team)
  df <- team_series(teams[1])
  for (i in 2:24){
    df <- rbind(df,team_series(teams[i]))
  }
  return(df)
}

series_schedule<- league_series()

series_schedule |> filter(Team == 'VAN') |> kbl() |> kable_classic(full_width=F)

write.csv(series_schedule,file='data/series_schedule.csv',row.names = F)
#save(series_schedule,file='rdata/series_schedule.rda')







#### STOP HERE #####




####### old

team_opponents <- function(tm = 'VAN', mos = c('Apr','May','Jun','Jul','Aug','Sep')){
  df <- sched |> filter(Month %in% mos & (H == tm | A == tm))
  df <- unique(df |> select(H,A,Month))
  park = c()
  opp = c()
  for (i in 1:nrow(df)){
    if (df$H[i]==tm){
      
      park[i] = ''
      opp[i] = df$A[i]
    }
    else{
      park[i] = '@'
      opp[i] = df$H[i]}
  }
  sf <- data.frame(Park = park,
                   Opponent = opp)
  sf$Month = df$Month
  sf <- sf |> unite('Opp',Park:Opponent,sep="",remove=TRUE) 
  
  sf2 <- sf |> group_by(Month) |> mutate(Opponents = paste(Opp, collapse = ", "))
  sf2$Team = tm
  sf2 <- unique(sf2 |> select(Team,Month,Opponents))
  return(sf2)
}

teamdf <- read.csv('csv/rosters.csv')
teams <- teamdf |> pull(Team)

series_schedule <- team_opponents(teams[1])
for (i in 2:24){
  series_schedule <- rbind(series_schedule,team_opponents(teams[i]))
}

save(series_schedule,file='rdata/series_schedule.rda')


sf <- team_monthly_opponents('VAN',mos[1])
for (i in 2:length(mos)){
  sf <- rbind(sf,team_monthly_opponents('VAN',mos[i]))
}

sf.binned <- sf |> 
  group_by(Month) %>%
  mutate(
    # Stack the dots upwards inside each bin
    x_pos = row_number()
  ) %>%
  ungroup() 

sf.binned$Month <- factor(sf.binned$Month, levels = rev(c("Jul", "Aug", "Sep")))

ggplot(sf.binned,aes(y = Month,x= x_pos,fill=Park,label=Opponent)) + 
  geom_point(alpha = .8,shape = 21, color = "black", size = 12) +
  scale_fill_manual(values = c('wheat','steelblue')) +
  guides(fill = guide_legend(override.aes = list(size = 3)))+
  # Overlay string labels directly inside the dots
  geom_text(size = 3, color = "black", fontface = "bold") +
  labs(
    title = "remaining series",
    x = "",
    y = "") +
  xlim(c(0.5,5.5))+
  theme_minimal() +
  theme(panel.grid = element_blank(),
        axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),
        legend.position = 'none')

