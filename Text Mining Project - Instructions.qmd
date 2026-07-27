---
title: "Text Mining Project"
author: "Jessica Kotlarek"
editor: visual
format:
  html:
    embed-resources: true  # make sure to leave this in, if you render to HTML
execute:
  echo: true  # make sure to leave this as true, so I can see your code
---

```{r setup}
library(tidyverse)
library(tidytext)
library(stringr)
library(knitr)
library(kableExtra)
library(babynames)
```

# Text Mining Project

-   This project is due at class time on Tuesday, March 17, 2026.
-   Answer all the questions using R.
-   You should submit 1) your rendered file as well as 2) this Quarto file. Submissions should be done on Blackboard.
-   Getting support - Failing to abide by these may result in a grade penalty up to and including getting no credit for the assignment.
    1.  You may use the internet to support your work for specific coding help, but you may not use the entire question as your prompt.
    2.  I have asked you (at the end) to report how much you used it.
    3.  You may not get support from any person, with the exception of Dr. Posner.
-   Grading
    -   A score (4 point scale) will be assigned for each question, as well as overall. Each question will be scored as an appropriate mix of the following rubrics.
        -   "Code" - accuracy, efficiency, readability, and innovation. Make sure to add comments to your code (either in the word processing section or R chunks).
        -   "Statistics" - appropriate methods chosen and justified with clear interpretations. Make sure to interpret each conclusion you make.
        -   "Data Visualization" - Accuracy, clarity, insight, design, and creativity. Make sure to label all final visualizations appropriately. You do not need to fully label intermediary visualizations that are not your final answer to a question.
-   Content Knowledge - this project uses the text from the TV show [Stranger Things](https://en.wikipedia.org/wiki/Stranger_Things). It is designed not to require specific content knowledge. Feel free to make assumptions that are reasonable (i.e. what constitutes a person's name). As is always the case, make sure to state any assumptions that you are making in the data cleaning and analysis process. As long as your assumption is reasonable (based on common knowledge and the given data), that's fine.

# 1) Stranger Things Data

I scraped the text from all seasons of Stranger Things from the web. You can find it in the file `Stranger-Things-Text.rds`.

**Read in the data.** **What is the structure of the dataset? What is the case? (This is not a complex task, but an important one to orient yourself to the data.)**

#### Reading in the data and looking at the structure

```{r read in the data}
st <- readRDS("~/Documents/Villanova/Data Science 2 - Michael Posner/Projects/Text Mining/Stranger-Things-Text.rds")

head(st)
glimpse(st)
```

The case is an episode. There are 3 columns, one denoting the season number (1-5), one denoting the respective episode in that season, and lastly, the scraped text/dialogue from that specific episode.

There are 42 episodes total across all 5 seasons.

# 2) Term Frequencies

### 2a) Most Common Word

**What is the most common word in all of the text? What is the most common non-stopword? You should include stopwords from a lexicon as well as at least a few common other words that appear in the play that lack context. (Content hint: "El" is a nickname for "Eleven", one of the characters).**

#### Cleaning up

```{r}
st <- st |> 
    # getting rid of all production notes and sound cues in the brackets (non-dialogue type text)
    mutate(text = str_remove_all(text, "\\[.*?\\]")) |> 
    # removing numbers that appeared at the start of some lines due to formatting from the original web-scraped text
    mutate(text = str_remove_all(text, "(\\r|\\n)\\s*[0-9]+\\s")) |> 
    # remove all remaining numbers
    mutate(text = str_remove_all(text, "[0-9]+"))

# much better
```

#### Tokenize text

```{r tokenize}
st_words0 <- st |> 
    mutate(row_number = row_number(), # just to help keep track
           # str_pad to add a 0 in front of single digit numbers so each episode number has 2 digits
           episode_id = paste0("S", season, "E", str_pad(episode, width = 2, pad = "0"))) |>
    unnest_tokens(word, text)

# 191,133 rows at initial tokenization
```

#### Cleaning step

```{r}
# when I got to 2d, I noticed that some of the names in the text contained apostrophes and weren't being calculated in, so I wanted to address this up here so the rest of my analysis using "st_words" is accurate

# list obtained from the internet (I haven't seen the show)
character_names <- c("eleven","el","mike","will","lucas","dustin","max","hopper","joyce","nancy","jonathan","steve",
                     "robin","eddie","billy","barb","karen","murray","enzo","argyle","vecna","brenner","henry",
                     "owens","bob","alexei","erica","suzie", "whatsit", "holly", "lonnie", "larry", "kline")

# pattern to detect character names and their possessive forms
name_pattern <- paste0("^(", paste(character_names, collapse = "|"), ")('?s)?$")

st_words <- st_words0 |>
    # if the token is a character name (or name's), remove the possessive "'s"
    mutate(word = if_else(str_detect(word, name_pattern),
                          str_remove(word, "'s$"),
                          word),
           # standardize alternate name forms so they count toward the same character
           word = case_when(word == "el" ~ "eleven",
                            # for some reason there was one instance of "henrys" that remained so the word must've been henrys's in the text
                            word == "henrys" ~ "henry",
                            # i looked this one up his name is larry kline
                            word == "kline" ~ "larry",
                            TRUE ~ word))

# checking to see how many instances were added when including the names with apostrophes
# originally
st_words0 |> filter(word %in% c("eleven","el","mike","will","lucas","dustin","max","hopper","joyce","nancy",
                                "jonathan","steve","robin","eddie","billy","barb","karen","murray","enzo",
                                "argyle","vecna","brenner","henry", "owens","bob","alexei","erica","suzie", 
                                "whatsit", "holly", "lonnie", "larry", "kline"))
# adding them in
st_words |> filter(word %in% c("eleven","el","mike","will","lucas","dustin","max","hopper","joyce","nancy",
                                "jonathan","steve","robin","eddie","billy","barb","karen","murray","enzo",
                                "argyle","vecna","brenner","henry", "owens","bob","alexei","erica","suzie", 
                                "whatsit", "holly", "lonnie", "larry", "kline")) 
```

The addition of names with apostrophes brings the overall character names mentioned count from 4,048 to 4,307! Good catch!

#### Find the most common word in all of the text (before removing stopwords)

```{r most common word in all of the text}
st_words |>
    count(word, sort = TRUE)
```

The most common word throughout the series is you. Let's now remove stopwords and a few other common words and try again.

#### Remove stopwords and checking what's left

```{r}
unique_stopwords <- stop_words |>
    distinct(word) |>
    filter(word != "will")   # remove all stopwords EXCEPT "will"

st_words_no_stopwords <- st_words |>
    anti_join(unique_stopwords, by = "word")

st_words_no_stopwords |>
    count(word, sort = TRUE)
```

I removed words if they were one of the 727 unique stopwords. I removed 191,133 - 56,656= 134,477 stopwords from the text. However, there are still extra words that don't provide meaning. Let's remove some of those too.

#### Removing other words that seem to not offer much meaning that show up a lot

```{r}
# seeing what words show up a lot that i could maybe remove
st_words_no_stopwords |>
    count(word, sort = TRUE)

# removing other meaningless words that show up a lot
# I don't want to remove too many since I am unfamiliar with the series and don't know if they might be significant but these seem like a good start and they show up a lot
other_stopwords <- tibble(word = c("yeah", "hey", "shit", "gonna", "uh", "guys", "sighs", "whoa", "understand", 
                                   "um", "talk", "gotta", "wanna", "time", "stop", "wait"))


st_words_no_stopwords_no_extras <- st_words_no_stopwords |> 
    anti_join(other_stopwords, by = "word")


# checking words to see if there are any additional meaningless words or names left with punctuation or numbers after removing a lot of things
st_words_no_stopwords_no_extras |>
    filter(str_detect(word, "[^a-z]")) |>
    count(word, sort = TRUE)
# okay need to remove some of these 
# these few seem appropriete to remove and all show up over 10 times throughout the series
st_words_clean_with_names <- st_words_no_stopwords_no_extras |>
    filter(!(word %in% c("should've", "could've", "what'd", "would've", "something's", "everything's", "someone's",
                         "that'll", "this'll", "where'd")))

st_words_clean_with_names |>
    filter(str_detect(word, "[^a-z]")) |>
    count(word, sort = TRUE)
# check to make sure that worked
# much better

# what's the most common word now?
st_words_clean_with_names |>
    count(word, sort = TRUE)
```

Now, after removing the stopwords and other seemingly meaningless words that show up a lot, the most common word is will, followed by a few other names. Let's see what happens when I remove names too.

#### Removing babynames and stranger things names

```{r removing names and other meaningless words that show up a lot}
# removing names that are in babynames dataset
name_words <- babynames |>
    distinct(name) |>
    mutate(name = tolower(name)) |> 
    filter(name != "god") |>   # for some reason i feel like "god" should stay, being that it is one of the the most common words before removing names, i wouldn't technically consider it a name since he's not actaully a character in the show (i looked this up)
    rename(word = name)

st_words_clean_no_babynames <- st_words_clean_with_names |>
    anti_join(name_words, by = "word")

# removing stranger things character names in case they aren't in babynames
# found the list on the internet since i haven't seen the show (its in the code above but just to be clear)
character_tibble <- tibble(word = character_names)

st_words_clean_no_names_at_all <- st_words_clean_no_babynames |>
    anti_join(character_tibble, by = "word")
```

I kept mom in because it is technically not a proper noun name and therefore might have some other significance in the show

#### Find the most common non-stopword, non-name in all of the text

```{r top word non stopword}
st_words_clean_no_names_at_all |>
    count(word, sort = TRUE)

# There are 36,363 words left in the text after cleaning, 6,881 are distinct
```

The most common non-stopwords, non-names in all of the text are mom, god, and home.

#### Investigating "god" being one of the most common words

```{r}
st |>
    unnest_tokens(trigram, text, token = "ngrams", n = 3) |>
    filter(str_detect(trigram, "\\bgod\\b")) |>
    count(trigram, sort = TRUE)
```

I see, I was curious in what context it was used. I feel like since it's used as an expression, I should take it out, since it doesn't offer real contextual meaning.

#### Update - removing "god"

```{r}
st_words_clean_no_names_at_all <- st_words_clean_no_names_at_all |>
    filter(word != "god")

st_words_clean_no_names_at_all |>
    count(word, sort = TRUE)
```

Now the most common words are mom, home, and stay, after removing "god" as a name

### 2b) Graph of Number of Words by Episode

#### Calculating and graphing

I am making the decision to use the data that doesn't include stopwords or names for this section

```{r graph words by episode}
words_by_episode <- st_words_clean_no_names_at_all |> 
    count(season, episode, episode_id, name = "n_words")

ggplot(words_by_episode, aes(x = episode_id, y = n_words, color = factor(season), group = 1)) +
    geom_line() +
    geom_point(size = 2) +
    labs(title = "Number of Words by Episode (no stopwords or names)",
         x = "Episode",
         y = "Number of Words",
         color = "Season") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
          plot.title = element_text(face = "bold"))
```

Based on the visualization, we can see that there are more (meaningful) words as the series goes on, especially in the later 2 seasons, 4 and 5. This could tell us that the episodes get longer as the seasons go on, or, it could be the case that the first few seasons are just filled with more silence, stopwords, or names, as new characters are introduced. The last episode has the most meaningful words, and this could make sense because finales tend to be longer to wrap things up.

### 2c) Villain Frequency by Season

**Make a graph of how many times each Villain is mentioned in each season. The following terms are considered Villains: "Demogorgon", "Flayer", "Vecna", and "Upside Down". (Content knowledge - you are welcome to include MORE than just those).**

#### Villain counts

For this task, I have to use the dataset that includes names, since I had removed Vecna as a name

```{r counting villain mentions}
# since unnest_tokens() splits on spaces, i count single-word villains from the clean data and count "upside down" from the original full text before tokenization

# counting villains in each season (single words)
villains_single <- st_words_clean_with_names |>
    filter(word %in% c("demogorgon", "flayer", "vecna")) |>
    count(season, word, name = "n") |>
    rename(villain = word)

# counting upside down in each season
villain_upside_down <- st |>
    unnest_tokens(bigram, text, token = "ngrams", n = 2) |>
    filter(bigram == "upside down") |>
    count(season, name = "n") |>
    mutate(villain = "upside down")

# combine
villain_counts <- bind_rows(villains_single, villain_upside_down) |>
    mutate(villain = str_to_title(villain)) |> 
    arrange(season, villain)
```

#### Villain frequency graph

```{r}
# calculate
season_totals <- villain_counts |>
    group_by(season) |>
    summarize(total = sum(n), .groups = "drop")

# scatterplot
# ggplot(villain_counts, aes(x = season, y = n, color = villain, group = villain)) +
#     geom_line() +
#     geom_point() +
#     geom_text(data = season_totals,
#               aes(x = season, y = total, label = total),
#               inherit.aes = FALSE,
#               vjust = -0.5) +
#     labs(title = "Villain Mentions per Season",
#          x = "Season",
#          y = "Number of Mentions",
#          color = "Villain") +
#     theme_minimal() +
#     theme(plot.title = element_text(face = "bold"))


# bar chart for another viz
# ggplot(villain_counts, aes(x = factor(season), y = n, fill = villain)) +
#     geom_col(position = "dodge") +
#     geom_text(data = season_totals,
#               aes(x = factor(season), y = total, label = total),
#               inherit.aes = FALSE,
#               vjust = -0.5) +
#     labs(title = "Villain Mentions per Season",
#          x = "Season",
#          y = "Number of Mentions",
#          fill = "Villain") +
#     theme_minimal() +
#     theme(plot.title = element_text(face = "bold"))


# reordering so the graph makes more visual sense
villain_counts <- villain_counts |>
  mutate(villain = factor(villain,
                          levels = c("Vecna", "Upside Down", "Flayer","Demogorgon")))

# best graph option of the 3 I tried
ggplot(villain_counts, aes(x = factor(season), y = n, fill = villain)) +
    geom_col() +  # stacked bars = total
    # total on top
    geom_text(data = season_totals,
              aes(x = factor(season), y = total, label = total),
              inherit.aes = FALSE,
              vjust = -0.5) +
    # label each villain inside the bar
    geom_text(aes(label = n),
              position = position_stack(vjust = 0.5),
              size = 3,
              color = "white") +
    labs(title = "Villain Mentions per Season",
         x = "Season",
         y = "Number of Mentions",
         fill = "Villain") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold"))
```

The totals on top are the total number of times any villain is mentioned in that season. In season 5 the total Villain mentions increases by more than double from season 4. Seasons 1 and 3 only mention 2 of the 4 villains and season 2 has 3 of 4 villains mentioned. We can see that as the series goes on, the show becomes more villainous (and probably scarier eek). Flayer doesn't show up until season 2 and Vecna doesn't show up until season 4.

### **2d) Character Names**

**Create a frequency distribution (either a graph or a table) of the number of times each character is mentioned. You will have to decide how to identify a character.**

#### Identifying characters

I have never seen the show, so I looked up a list of the major character names to do this analysis.

```{r}
# the list of names i got from the internet is:
character_names

characters <- st_words_clean_with_names |> 
    filter(word %in% character_names)
```

#### Character frequency graph

I created 2 different graphs here, a bar chart and a line/scatter plot

```{r character frequency graph}
# bar chart
characters |>
    count(word, season) |>
    group_by(word) |>
    mutate(total = sum(n)) |>
    mutate(word = str_to_title(word)) |>
    ggplot(aes(x = reorder(word, total), y = n, fill = factor(season))) +
    geom_col() +
    labs(title = "Character Mentions by Season",
         x = "Character",
         y = "Number of Mentions",
         fill = "Season") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
          plot.title = element_text(face = "bold"))


# scatter / line plot of the top 5 characters mentioned for a more narrow scope
top_chars <- characters |>
    count(word, sort = TRUE) |>
    slice_head(n = 5) |>
    pull(word)

characters |>
    filter(word %in% top_chars) |>
    count(word, season) |>
    mutate(word = str_to_title(word)) |>
    ggplot(aes(x = season, y = n, color = word, group = word)) +
    geom_line(linewidth = .5) +
    geom_point() +
    labs(title = "Top Character Mentions by Season",
         x = "Season",
         y = "Number of Mentions",
         color = "Character") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold"))
```

The bar chart shows us which characters are mentioned the most throughout the series. We can see that will's name is mentioned the most, followed by eleven (also known as el). Argyle's name is said the least, and only shows up in season 4.

To see a more narrow scope, I also created a line/scatterplot of the top 5 characters that we mentioned, Eleven, Max, Mike, Nancy, and Will were included. One thing that stands out to me is that Will's name is said over 250 times in season 1 and then drops off to less than 100 in season 3 before rising again. Max isn't introduced until season 2, but still remains in the top 5 mentioned characters despite this.

# 3) Sentiment Analysis

**Create a graph of sentiment ratio (positive / negative) by episode.**

#### \* NO REVERSAL - Calculating sentiment ratios by episode

```{r calculating sentiment ratios by episode and graphing}

# calculating sentiment ratios by episode
ratios <- st_words |> 
    inner_join(sentiments, by = "word") |> 
    group_by(season, episode, episode_id) |> 
    summarize(pos_sent = sum(sentiment == "positive"),
              neg_sent = sum(sentiment == "negative"),
              sent_score = pos_sent - neg_sent,
              sent_ratio = pos_sent / neg_sent,
              .groups = "drop") 
# look at table
ratios
```

#### \* NO REVERSAL - Graphing sentiment ratios by episode

```{r}
# bar graph
# ggplot(ratios) +
#     geom_col(aes(x = reorder(episode_id, sent_ratio), y = sent_ratio, fill = factor(season))) +
#     labs(title = "Sentiment Ratio by Episode (without reversals)",
#          x = "Episode",
#          y = "Sentiment Ratio (positive/negative)",
#          fill = "Season") +
#     theme_minimal() +
#     theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#           plot.title = element_text(face = "bold"))


# line/scatterplot
# better of the 2 plots
st_plotly <- ggplot(ratios, aes(x = episode_id, y = sent_ratio, group = 1)) +
    geom_line(aes(color = factor(season))) +
    geom_point(aes(color = factor(season)), size = 2) +
    labs(title = "Sentiment Ratio by Episode (withuot reversals)",
         x = "Episode",
         y = "Sentiment Ratio (positive/negative)",
         color = "Season") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
          plot.title = element_text(face = "bold"))

ggplotly(st_plotly)
```

This is interesting to look at, but lets include reversals and then make our conclusions from there.

\* WITH REVERSAL - Calculating sentiment ratios by episode

```{r}
# checking for common reversal words
st_words |> 
    filter(word %in% c("not", "no", "never", "nor", "nay", "nothing", "neither", "hardly", "without", "barely", "none", "aint"))

# these are the 12 reversal words I chose to include that all show up in the text
reversal_words <- c("not", "no", "never", "nor", "nay", "nothing", "neither", "hardly", "without", "barely", "none", "aint")

# creating bigrams and changing sentiments if reversal word is word #1
bigrams <- st |>
    mutate(row_number = row_number(), # just to help keep track
           # str_pad to add a 0 in front of single digit numbers so each episode number has 2 digits
           episode_id = paste0("S", season, "E", str_pad(episode, width = 2, pad = "0"))) |>
    unnest_tokens(bigram, text, token = "ngrams", n = 2) |>
    separate(bigram, into = c("word1", "word2"), sep = "\\s+") |>
    inner_join(sentiments |> rename(sentiment0 = sentiment),
               by = c("word2" = "word")) |>
    mutate(sentiment = case_when(word1 %in% reversal_words & sentiment0 == "positive" ~ "negative",
                                 word1 %in% reversal_words & sentiment0 == "negative" ~ "positive",
                                 TRUE ~ sentiment0))

# checking how many / which ones changed
bigrams |>
    filter(sentiment0 != sentiment) |>
    count(sentiment0, sentiment)
# 313 changed
# its surprisingly about an even split on which direction they changed to, so i don't think this will change the graph too significantly from above


# calculating sentiment ratios now with reversals
ratios_reversed <- bigrams |>
    group_by(season, episode, episode_id) |>
    summarize(pos_sent = sum(sentiment == "positive"),
              neg_sent = sum(sentiment == "negative"),
              sent_score = pos_sent - neg_sent,
              sent_ratio = pos_sent / neg_sent,
              .groups = "drop")
# look at table
ratios_reversed
```

#### \* WITH REVERSAL - Graphing sentiment ratios by episode

```{r}
# ggplot(ratios_reversed) +
#     geom_col(aes(x = reorder(episode_id, sent_ratio), y = sent_ratio, fill = factor(season))) +
#     labs(title = "Sentiment Ratio by Episode (with reversals)",
#          x = "Episode",
#          y = "Sentiment Ratio (positive/negative)",
#          fill = "Season") +
#     theme_minimal() +
#     theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
#           plot.title = element_text(face = "bold"))

# line/scatterplot
ggplot(ratios_reversed, aes(x = episode_id, y = sent_ratio, group = 1)) +
    geom_line(aes(color = factor(season))) +
    geom_point(aes(color = factor(season)), size = 2) +
    labs(title = "Sentiment Ratio by Episode (with reversals)",
         x = "Episode",
         y = "Sentiment Ratio (positive/negative)",
         color = "Season") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
          plot.title = element_text(face = "bold"))
```

In the bar chart, we see a very very similar distribution to what we saw before, before I did the reversals.

We can see that just about half of the episodes have a negative sentiment and the other (about) half have a positive sentiment. Season 2 episode 7 has the most negative sentiment and season 1 episode 5 has the most positive sentiment. It looks like season 3 overall has a higher sentiment compared to the other seasons.

More specifically in the scatterplot I was especially looking for the highest sentiments by season to be in season finales but we don't exactly see that here which is interesting. However, while not necessarily the highest of the seasons, in season 2, 4, and 5 the episode(s) right before the finale dip down to be more negative, before bouncing back up and increasing in the finale. I am assuming this is related to the characters managing the main conflicts of the seasons before they get resolved, however this happens only in these seasons, 2, 4, and 5.

# 4) TFIDF

**Create a TFIDF by 1) season and by 2) episode to determine what each one was about. You should remove stopwords (from 2a) and character names (from 2d) for this task.** **(If you have seen the show, comment on what you find, but if you have not seen it, this won't make as much sense...)**

#### TFIDF Analytic dataset

```{r}
# analytic dataset for tfidf
# no names, stopwords, or other seemingly meaningless words
tfidf_data <- st_words_clean_no_names_at_all
```

#### 1) TFIDF by season calculations

```{r tfidf by season}
# dataset with no names, stopwords, or other seemingly meaningless words is tfidf_data

# IDF by season
# using adjusted idf becuase anything that appears in all documents has a tfidf of 0
st_season_idf <- tfidf_data |> 
    distinct(season, word) |> # distinct words only
    count(word) |> # document frequencies
    rename(Dt = n) |> # names properly
    mutate(DF = Dt / {tfidf_data |> distinct(season) |> nrow()},
           DF_adj = Dt / (1 + {tfidf_data |> distinct(season) |> nrow()}),
           IDF = log(1 / DF),
           IDF_adj = log(1 / DF_adj)) 
st_season_idf |> arrange(desc(IDF_adj)) |> head(20)

# merge tf and idf by season
st_season_tfidf <- tfidf_data |>
    count(season, word) |> # term frequencies (not relative) 
    group_by(season) |> 
    mutate(TF = n / sum(n)) |> # term frequencies (yes, relative)
    ungroup() |> 
    left_join(st_season_idf) |> 
    mutate(TFIDF = TF * IDF,
           TFIDF_adj = TF * IDF_adj)
```

#### 1) TFIDF by season - graph

```{r}
# graph by season
st_season_tfidf |> 
    group_by(season) |>
    slice_max(TFIDF_adj, n = 5) |>
    ungroup() |>
    ggplot() +
    aes(TFIDF_adj, word |> reorder_within(TFIDF_adj, season), fill = factor(season)) +
    geom_col(show.legend = FALSE) +
    facet_wrap(~season, scales = "free") +
    scale_y_reordered() +
    labs(title = "TFIDF by Season",
         x = "TFIDF Score",
         y = "Important Words") +
    theme(axis.text.x = element_text(angle = 60,  hjust = 1),
          plot.title = element_text(face = "bold"))

st_season_tfidf |> arrange(desc(TFIDF_adj))
```

Here, we can see the main important words/themes from each season based on the TFIDF. Without having seen the show, its hard to explain what this all could mean. I decided on n=5, however some display more than 5 due to ties in TFDIF score.

#### 2) TFIDF by episode - calculations

```{r}
# dataset with no names, stopwords, or other seemingly meaningless words is tfidf_data

# number of episode documents
n_episodes <- tfidf_data |>
    distinct(episode_id) |>
    nrow()

# IDF by episode
# using adjusted idf because anything that appears in all documents has a tfidf of 0
st_episode_idf <- tfidf_data |>
    distinct(episode_id, word) |>   # distinct words only
    count(word) |>                  # document frequencies
    rename(Dt = n) |>               # rename count column
    mutate(DF = Dt / n_episodes,
           DF_adj = Dt / (1 + n_episodes),
           IDF = log(1 / DF),
           IDF_adj = log(1 / DF_adj))

# merge TF and IDF by episode
st_episode_tfidf <- tfidf_data |>
    count(season, episode, episode_id, word) |>   # term frequencies
    group_by(episode_id) |>
    mutate(TF = n / sum(n)) |>                    # relative term frequency
    ungroup() |>
    left_join(st_episode_idf, by = "word") |>
    mutate(TFIDF = TF * IDF,
           TFIDF_adj = TF * IDF_adj)

st_episode_tfidf |> arrange(desc(TFIDF_adj))
```

#### 2) TFIDF by episode - kable table

```{r}
# creating a kable table instead of a graph or facets because 42 episodes is too to fit in a readable graph
table_data <- st_episode_tfidf |>
    group_by(season, episode, episode_id) |>
    slice_max(TFIDF_adj, n = 3) |>
    ungroup() |>
    arrange(season, episode, desc(TFIDF_adj)) |>
    select(season, episode, episode_id, word, TFIDF_adj)

kable(table_data, digits = 4, caption = "Top TF-IDF Words by Episode") |>
    kable_styling(full_width = FALSE) |>
    group_rows(index = table(table_data$episode_id))
```

This table depicts the most important themes/words in each episode of Stranger Things, in comparison to each episode. For example, the words fireball, troglodytes, and cast appear multiple times in S1E01, but they do not appear often in other episodes, suggesting they are specific to the events or themes introduced in that episode. I chose to display only the top 3 here, yet again, if there are ties more words are displayed.\

# 5) Further Explorations (Optional)

I don't really know the show, but am kind of curious what 3-word phrases are said the most throughout the series and want to look at the frequency throughout the series

#### Trigram analysis

```{r}
trigrams <- st |>
    unnest_tokens(trigram, text, token = "ngrams", n = 3)

top_trigrams <- trigrams |>
    count(trigram, sort = TRUE) |>
    slice_max(n, n = 5)

# calculating totals to be able to add them to the end of lines
trigram_totals <- trigrams |>
    semi_join(top_trigrams, by = "trigram") |>
    count(trigram, name = "total")

label_data <- trigrams |>
    semi_join(top_trigrams, by = "trigram") |>
    count(season, trigram) |>
    group_by(trigram) |>
    filter(season == max(season)) |>
    ungroup() |>
    left_join(trigram_totals, by = "trigram")

# graph it to see the trends
trigrams |>
    semi_join(top_trigrams, by = "trigram") |>
    count(season, trigram) |>
    ggplot(aes(x = factor(season), y = n, color = trigram, group = trigram)) +
    geom_line() +
    geom_point() +
    geom_text(data = label_data, aes(label = total), hjust = -0.4, show.legend = FALSE) +
    labs(title = "Top Trigram Frequencies by Season",
         x = "Season",
         y = "Count",
         color = "Phrase") +
    theme_minimal()

# checking to see if "what are you" comes from "what are you doing"
fourgrams <- st |>
    unnest_tokens(fourgram, text, token = "ngrams", n = 4)

top_fourgrams <- fourgrams |>
    count(fourgram, sort = TRUE) |>
    slice_max(n, n = 2)
```

From this analysis, we can see that in general throughout the series there seems to be a lot of confusion and panic within the text, with the most common 3-word phrase being "I don't know" which shows up exactly 2x more than the next highest, "what are you", and 99/164 of them stem from "what are you doing" (checked after plotting). They seem to know more (less "i don't know"s) in season 3 compared to the relation to the rest of the series. I wonder what they figured out!\

# 6) Comments

**Please answer the following questions:**

1.  How familiar are you with the show "Stranger Things"? (Never seen it / watched some of it / watched it / huge fun)

    Never seen it

2.  When you needed coding support, where did you go? (Google, which LLM?, Github Copilot, etc.)

    ChatGPT/Safari

3.  How often did you seek coding support? (I expect answers ranging from never to a few times per assignment to a few times per chunk to for every function that I ran)

    I used it just a bit, I more so relied on the in class lecture notes and homework practices. I did use it after writing each chunk to look over syntax things and make sure I was on the right track. I used it to help me write the function that fixed the names with apostrophes too.
