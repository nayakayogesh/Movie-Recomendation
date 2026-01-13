library(dplyr)
library(arules)
library(arulesViz)
library(ggplot2)

# -------------------------
# 1. Load and clean dataset
# -------------------------
df <- read.csv("./movie-data-set/imdb.csv", stringsAsFactors = FALSE)

# Drop unnecessary columns
df <- df %>% select(-Poster_Link, -Runtime, -Overview, -Meta_score, -No_of_Votes, -Gross)

# -------------------------
# 2. Helper function to split genres
# -------------------------
split_genres <- function(x) {
  g <- unlist(strsplit(x, ","))
  g <- trimws(g)
  paste0("Genre_", g)
}

# -------------------------
# 3. Build transactions
# -------------------------
transactions_list <- apply(df, 1, function(row) {
  
  items <- c()
  
  # genres
  items <- c(items, split_genres(row["Genre"]))
  
  # director
  items <- c(items, paste0("Director_", trimws(row["Director"])))
  
  # stars
  stars <- c(row["Star1"], row["Star2"], row["Star3"], row["Star4"])
  stars <- trimws(stars)
  stars <- stars[stars != ""]
  items <- c(items, paste0("Star_", stars))
  
  items
})

trans <- as(transactions_list, "transactions")

# -------------------------
# 4. Data Exploration Plots
# -------------------------

# a) Genre distribution
genre_list <- unlist(strsplit(df$Genre, ","))
genre_list <- trimws(genre_list)
genre_df <- as.data.frame(table(genre_list))

ggplot(genre_df, aes(x=reorder(genre_list, Freq), y=Freq)) +
  geom_bar(stat="identity", fill="steelblue") +
  coord_flip() +
  labs(title="Genre Distribution", x="Genre", y="Count")

# b) Top 20 directors
director_df <- df %>%
  count(Director) %>%
  arrange(desc(n)) %>%
  top_n(20)

ggplot(director_df, aes(x=reorder(Director, n), y=n)) +
  geom_bar(stat="identity", fill="darkgreen") +
  coord_flip() +
  labs(title="Top 20 Directors", x="Director", y="Movie Count")

# c) Top 20 stars
stars <- c(df$Star1, df$Star2, df$Star3, df$Star4)
stars <- trimws(stars)
stars_df <- as.data.frame(table(stars))
stars_df <- stars_df %>% arrange(desc(Freq)) %>% top_n(20)

ggplot(stars_df, aes(x=reorder(stars, Freq), y=Freq)) +
  geom_bar(stat="identity", fill="orange") +
  coord_flip() +
  labs(title="Top 20 Stars by Movie Count", x="Star", y="Count")

# -------------------------
# 5. Item frequency plot for transactions
# -------------------------
itemFrequencyPlot(trans, topN=20, type="absolute", col="purple", main="Top 20 Items (Genres/Directors/Stars)")

# Sparse matrix plot
image(trans, main="Sparse Transaction Matrix")

# -------------------------
# 6. Apriori association rules
# -------------------------
rules <- apriori(
  trans,
  parameter = list(
    support = 0.01,
    confidence = 0.6
  )
)

# Inspect top 10 rules by lift
inspect(sort(rules, by = "lift")[1:30])

# -------------------------
# 7. Rule visualization
# -------------------------

# a) Scatter plot of support vs confidence
plot(rules, measure=c("support","confidence"), shading="lift")

# b) Graph-based plot for top 20 rules
top_rules <- head(sort(rules, by="lift"), 20)
plot(top_rules, method="graph", engine="htmlwidget")  # interactive if in RStudio

# c) Grouped matrix plot
plot(top_rules, method="grouped")

# d) Parallel coordinates plot
plot(top_rules, method="paracoord", control=list(reorder=TRUE))
