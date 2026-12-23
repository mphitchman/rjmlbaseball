library(dplyr) 
d22 <- read.csv('csv/drafts_old/draft22.csv')
d23 <- read.csv('csv/drafts_old/draft23.csv')
d24 <- read.csv('csv/drafts_old/draft24.csv')
d24$Player <- gsub("2023 ", "", d24$Player, fixed = TRUE)
d25 <- read.csv('csv/drafts_old/draft25.csv')
d26 <- read.csv('csv/drafts_old/draft26.csv')

d26 <- d26 |> mutate(Round = d25$Round,
                     Pick = d25$Pick)
d26 <- d26 |> select(Round,Pick,orig_team,current_team,player,overall)
colnames(d26) = colnames(d25)

df <- rbind(d22 |> mutate(Year = '2022'),
            d23 |> mutate(Year = '2023'),
            d24 |> mutate(Year = '2024'),
            d25 |> mutate(Year = '2025'),
            d26 |> mutate(Year = '2026'))

df <- df |> select(Year,everything()) |> arrange(desc(Year),Round,Pick)
colnames(df)=c("Year","Round","Pick","Orig_Team","Team","Player","Overall")

for (i in 1:nrow(df)){
  if (is.na(df$Team[i])){
    df$Team[i] = ""
  }
  if (df$Team[i] == ""){
    df$Team[i] = df$Orig_Team[i]
  }
}

sum(table(df$Team))


write.csv(df, file = 'data/old_drafts.csv',row.names = F)
