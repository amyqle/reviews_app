tokenize <- function(text) {
  text <- tolower(text)
  text <- gsub("[^a-z]+", " ", text)
  strsplit(trimws(text), " +")
}

train_tokens <- tokenize(train_reviews$review_text)

word_counts <- sort(table(unlist(train_tokens)), decreasing = TRUE)

# keep up to 2500 words that occur at least five times in training
keep <- nchar(names(word_counts)) >= 2 & word_counts >= 5
vocabulary <- head(names(word_counts)[keep], 2500)

head(vocabulary, 10)
length(vocabulary)

# count vocabulary words within one recommendation class
count_class_words <- function(label) {
  class_tokens <- unlist(train_tokens[train_reviews$recommended == label])
  word_ids <- match(class_tokens, vocabulary)
  tabulate(word_ids[!is.na(word_ids)], nbins = length(vocabulary))
}

counts_no <- count_class_words(0)
counts_yes <- count_class_words(1)
prior_yes <- mean(train_reviews$recommended == 1)

# estimate word probabilities for a given smoothing value
fit_model <- function(alpha = 1) {
  smoothed_no <- counts_no + alpha
  smoothed_yes <- counts_yes + alpha
  
  list(
    prob_no = smoothed_no / sum(smoothed_no),
    prob_yes = smoothed_yes / sum(smoothed_yes),
    prior_yes = prior_yes
  )
}

model <- fit_model()

predict_review <- function(review, fitted_model) {
  words <- tokenize(review)[[1]]
  word_ids <- match(words, vocabulary)
  word_ids <- word_ids[!is.na(word_ids)]
  
  if (length(word_ids) == 0) {
    return(NA_real_)
  }
  
  log_yes <- log(fitted_model$prior_yes) +
    sum(log(fitted_model$prob_yes[word_ids]))
  
  log_no <- log(1 - fitted_model$prior_yes) +
    sum(log(fitted_model$prob_no[word_ids]))
  
  plogis(log_yes - log_no)
}

test_scores <- vapply(
  test_reviews$review_text,
  predict_review,
  numeric(1),
  fitted_model = model
)

# review can be scored if it contains a word from the vocabulary
scored <- !is.na(test_scores)

actual <- test_reviews$recommended[scored]
predicted <- as.integer(test_scores[scored] >= 0.50)

test_accuracy <- mean(predicted == actual)
baseline_accuracy <- mean(actual == 1)