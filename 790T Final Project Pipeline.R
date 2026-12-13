
library(readxl)
library(writexl)
library(httr2)
library(jsonlite)
library(dplyr)
library(purrr)
library(progress)

# 1. Load data
songs <- read_excel("C:/Users/nickb/Downloads/lyrics_pilot1.xlsx")

# 2. Define classification prompt
classification_prompt <- function(lyrics) {
  paste0(
    "Classify the overall emotional tone and themes of the supplied song lyrics.\n\n",
    "Rules:\n",
    "1. Tone must be positive, negative, mixed, or neutral.\n",
    "2. Identify two dominant themes. Each must be a single word.\n",
    "3. Base classifications entirely on the lyrics.\n",
    "4. Do not use the song title, artist, year, or outside information.\n",
    "5. Identify whether explicit sexual language is present (Y/N).\n",
    "6. Identify whether expletives are present (Y/N).\n",
    "7. Return only a valid JSON object with these exact keys:\n",
    '{"tone":"...", "theme_1":"...", "theme_2":"...", ',
    '"sexual_language":"...", "expletives":"..."}\n\n',
    "SONG LYRICS:\n",
    lyrics
  )
}

# 3. Function to classify one song
classify_song <- function(lyrics) {
  
  if (is.na(lyrics) || !nzchar(trimws(lyrics))) {
    return(list(
      tone = NA_character_,
      theme_1 = NA_character_,
      theme_2 = NA_character_,
      sexual_language = NA_character_,
      expletives = NA_character_
    ))
  }
  
  response <- request("http://localhost:11434/api/chat") |>
    req_method("POST") |>
    req_body_json(list(
      model = "gemma3:4b",
      messages = list(
        list(
          role = "user",
          content = classification_prompt(lyrics)
        )
      ),
      format = "json",
      stream = FALSE,
      options = list(temperature = 0)
    )) |>
    req_timeout(300) |>
    req_perform()
  
  result <- resp_body_json(response)
  
  # Parse JSON response
  classification <- fromJSON(result$message$content)
  
  # Validate output
  required_keys <- c(
    "tone", "theme_1", "theme_2",
    "sexual_language", "expletives"
  )
  
  if (!all(required_keys %in% names(classification))) {
    stop("Missing classification keys")
  }
  
  if (!classification$tone %in%
      c("positive", "negative", "mixed", "neutral")) {
    stop("Invalid tone classification")
  }
  
  if (!classification$sexual_language %in% c("Y", "N") ||
      !classification$expletives %in% c("Y", "N")) {
    stop("Invalid Y/N classification")
  }
  
  classification
}

# 4. Apply classification to every song with progress tracking

total_songs <- length(songs$Lyrics)

pb <- progress_bar$new(
  format = "Analyzing lyrics [:bar] :percent | Song :current/:total | ETA: :eta",
  total = total_songs,
  clear = FALSE,
  width = 70
)

results <- map(songs$Lyrics, function(x) {
  
  result <- tryCatch(
    classify_song(x),
    error = function(e) {
      message("\nClassification error: ", conditionMessage(e))
      list(
        tone = NA_character_,
        theme_1 = NA_character_,
        theme_2 = NA_character_,
        sexual_language = NA_character_,
        expletives = NA_character_
      )
    }
  )
  
  pb$tick()
  
  result
})

# 5. Combine results with original dataset
classified_songs <- bind_cols(
  songs,
  tibble(
    tone = map_chr(results, "tone"),
    theme_1 = map_chr(results, "theme_1"),
    theme_2 = map_chr(results, "theme_2"),
    sexual_language = map_chr(results, "sexual_language"),
    expletives = map_chr(results, "expletives")
  )
)

# 6. Export completed dataset
write_xlsx(
  classified_songs,
  "classified_lyrics.xlsx"
)

# Check results
head(classified_songs)
