reviews <- read.csv("clothing_reviews.csv", check.names = FALSE)

reviews <- reviews[c("Clothing ID", "Review Text", "Recommended IND")]
names(reviews) <- c("product_id", "review_text", "recommended")

has_text <- !is.na(reviews$review_text) &
  nzchar(trimws(reviews$review_text))

clean_reviews <- reviews[has_text, ]

nrow(clean_reviews)
table(clean_reviews$recommended)

set.seed(42)

# reproducible sample of 8,000 usable reviews
reviews_sample <- clean_reviews[
  sample.int(nrow(clean_reviews), size = 8000),
]

# 20% of clothing items for the test set
product_ids <- unique(reviews_sample$product_id)
test_ids <- sample(product_ids, size = floor(0.20 * length(product_ids)))

in_test <- reviews_sample$product_id %in% test_ids

train_reviews <- reviews_sample[!in_test, ]
test_reviews <- reviews_sample[in_test, ]

nrow(train_reviews)
nrow(test_reviews)
length(intersect(train_reviews$product_id, test_reviews$product_id))