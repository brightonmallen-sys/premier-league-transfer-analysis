#Sportradar Soccer API
#What calls interest me?
library(httr)
#use GET function

#TESTING
competition_info <- GET("https://api.sportradar.com/soccer/trial/v4/openapi/swagger/index.html#/competitions/getCompetitionInfo")

status_code(competition_info)
#200 means OK
library(jsonlite)
data <- fromJSON(content(competition_info, "text"))

api_key <- "EiFKqey33T0CkuI6JQSBRVoMgaHTqV3J61IG2xDS"

comp_info_url <- GET("https://api.sportradar.com/soccer/trial/v4/en/competitions?api_key=EiFKqey33T0CkuI6JQSBRVoMgaHTqV3J61IG2xDS")
comp_info <- fromJSON(content(comp_info_url, "text"))

raw_content <- content(comp_info_url, "text")
print(comp_info_url)  # Make sure this looks right

response <- GET(comp_info_url)
status_code(response)  # Should be 200 for success, you're probably getting 404

# See what the actual error is
content(response, "text")

#INPUT TRANSFERS DATA
library(httr)
library(jsonlite)
api_key <- "EiFKqey33T0CkuI6JQSBRVoMgaHTqV3J61IG2xDS"
# API parameters
access_level <- "trial" 
language_code <- "en"
season_id <- "sr:season:118689"  
format <- "json"
# Build the URL
base_url <- "https://api.sportradar.com/soccer"
endpoint <- paste0(base_url, "/", access_level, "/v4/", language_code, 
                   "/seasons/", season_id, "/transfers.", format)
print(endpoint)  # Check the URL looks right
# Call the API
response <- GET(endpoint, query = list(api_key = api_key))
# Check status
print(paste("Status code:", status_code(response)))
# Parse the data if successful
if (status_code(response) == 200) {
  transfers_data <- fromJSON(content(response, "text"))
  print(names(transfers_data))  # See what data is available
} else {
  print("Error:")
  print(content(response, "text"))
}
# Look at the structure
str(transfers_data, max.level = 2)
# If transfers are in a nested list
if ("transfers" %in% names(transfers_data)) {
  transfers_df <- as.data.frame(transfers_data$transfers)
  head(transfers_df)
}

#INPUT PLAYERS AND STANDINGS DATA
# API parameters
access_level <- "trial"
language_code <- "en"
season_id <- "sr:season:118689"  # Same season as transfers
format <- "json"

# Base URL
base_url <- "https://api.sportradar.com/soccer"

# ===== GET PLAYERS DATA =====
players_endpoint <- paste0(base_url, "/", access_level, "/v4/", language_code, 
                           "/seasons/", season_id, "/players.", format)

print("Fetching players data...")
players_response <- GET(players_endpoint, query = list(api_key = api_key))

if (status_code(players_response) == 200) {
  players_data <- fromJSON(content(players_response, "text"))
  print(paste("✓ Players data retrieved"))
  print(names(players_data))
  
  # Create dataframe if players exist
  if ("season_players" %in% names(players_data)) {
    players_df <- as.data.frame(players_data$season_players)
    print(paste("Found", nrow(players_df), "players"))
  }
} else {
  print(paste("Players error:", status_code(players_response)))
  print(content(players_response, "text"))
}

# ===== GET STANDINGS DATA =====
standings_endpoint <- paste0(base_url, "/", access_level, "/v4/", language_code, 
                             "/seasons/", season_id, "/standings.", format)

print("Fetching standings data...")
standings_response <- GET(standings_endpoint, query = list(api_key = api_key))

if (status_code(standings_response) == 200) {
  standings_data <- fromJSON(content(standings_response, "text"))
  print(paste("✓ Standings data retrieved"))
  print(names(standings_data))
  
  # Create dataframe if standings exist
  if ("standings" %in% names(standings_data)) {
    standings_df <- as.data.frame(standings_data$standings)
    print(paste("Found", nrow(standings_df), "standing entries"))
  }
} else {
  print(paste("Standings error:", status_code(standings_response)))
  print(content(standings_response, "text"))
}

# View what you got
print("=== SUMMARY ===")
print(paste("Transfers:", nrow(transfers_df), "records"))
print(paste("Players:", nrow(players_df), "records"))
print(paste("Standings:", nrow(standings_df), "records"))

#after looking at the standings data frame, I don't really see anything interesting to analyze

#WRANGLING AND ANALYSIS
library(tidyverse)
names(transfers_df)
app_transfers_data <- transfers_df |>
  select(player, to_competitor, from_competitor)

app_transfers_data <- app_transfers_data |>
  mutate(player_id = player$id,
         player_name = player$name,
         position = player$type) |>
  select(player_id, player_name, position, to_competitor, from_competitor)
#same for player dataset
names(players_df)
app_players_data <- players_df |>
  mutate(player_id = id,
         player_name = name,
         position = type) |>
  select(player_id, player_name, position)
#I don't need to use the players dataset, because it has the same data that I'm looking for in transfers

#ANALYSIS
#questions:
#which position saw the most transfers?
#which club had the most incoming transfers?
#Did any players transfer multiple times in the year?

#position frequency
library(ggplot2)
# Count frequency of each position
position_counts <- table(app_transfers_data$position)
position_df <- as.data.frame(position_counts)
colnames(position_df) <- c("Position", "Count")
print(position_df)

ggplot(position_df, aes(x = Position, y = Count, fill = Position)) +
  geom_bar(stat = "identity") +
  labs(title = "Transfer Frequency by Position",
       x = "Position",
       y = "Number of Transfers") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))

#club with most incoming transfers
incoming_counts <- table(app_transfers_data$to_competitor)
incoming_df <- as.data.frame(incoming_counts)
colnames(incoming_df) <- c("Club", "Transfers")
# Sort by number of transfers (descending)
incoming_df <- incoming_df[order(-incoming_df$Transfers), ]
# Show top 10 clubs
top_10_incoming <- head(incoming_df, 10)
print(top_10_incoming)

ggplot(top_10_incoming, aes(x = reorder(Club, Transfers), y = Transfers, fill = Transfers)) +
  geom_bar(stat = "identity") +
  coord_flip() +  # Makes it horizontal for easier reading
  scale_fill_gradient(low = "#4ECDC4", high = "#FF6B6B") +
  labs(title = "Top 10 Clubs by Incoming Transfers",
       x = "Club",
       y = "Number of Incoming Transfers") +
  theme_minimal() +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))

#find club names
competitors_endpoint <- paste0(base_url, "/", access_level, "/v4/", language_code, 
                               "/seasons/", season_id, "/competitors.", format)

print("Fetching competitors data...")
competitors_response <- GET(competitors_endpoint, query = list(api_key = api_key))

if (status_code(competitors_response) == 200) {
  competitors_data <- fromJSON(content(competitors_response, "text"))
  print("✓ Competitors data retrieved")
  print(names(competitors_data))
  
  # Create dataframe
  if ("season_competitors" %in% names(competitors_data)) {
    competitors_df <- as.data.frame(competitors_data$season_competitors)
    print(paste("Found", nrow(competitors_df), "teams"))
    print(head(competitors_df))
  }
} else {
  print(paste("Error:", status_code(competitors_response)))
  print(content(competitors_response, "text"))
}