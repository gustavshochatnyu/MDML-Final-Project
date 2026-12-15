library(tidyverse)
library(lubridate)
library(ellmer)
library(ranger)
library(text2vec)
library(glmnet)
library(Matrix)
library(SnowballC)

# ---- 0. Settings ----
TEST_BATCHES <- NULL                   # NULL = full run
MODEL        <- "gemini-3.5-flash-lite"
N_SAMPLE     <- 10000                  # keep at 10000: reproduces the first run's random sample
TOP_N        <- 100000                 # also label the 100k most common combinations
BATCH_SIZE   <- 200                    # drop to 150 if many batches save partially
SLEEP_SECS   <- 7                      # raise to ~15 if you hit token-per-minute errors
MAX_CHARS    <- 300
LABEL_FILE   <- "data/closure_labels_sample.csv"
FINAL_FILE   <- "data/permits_with_closure.csv"
set.seed(2026)

# =========================================================
# PART 1: PREPARE DATA (uses `permits` already loaded)
# =========================================================

permits_use <- permits %>%
  mutate(across(c(work_start, work_end),
                ~ if (is.character(.x)) ymd_hms(.x) else .x)) %>%
  filter(
    !is.na(district_code),
    is.na(permitstatusshortdesc) | permitstatusshortdesc != "VOIDED AFTER ISSUE",
    !permitstatusshortdesc %in% c("FEE REVIEW", "PERMIT HELD FOR EXTERNAL REVIEW"),
    work_end >= ymd_hms("2024-01-01 00:00:00"),
    work_start < ymd_hms("2026-01-01 00:00:00")
  ) %>%
  mutate(
    scara_fee = str_detect(str_to_lower(coalesce(permit_text, "")),
                           "filing fee for scara"),
    emergency = !is.na(emergencyissuedate),
    across(c(permitpurposecomments, permitlocationcomments),
           ~ str_squish(str_to_lower(.x)))
  )

message("Permits after filters: ", nrow(permits_use))
message("SCARA filing fees: ", sum(permits_use$scara_fee))

closure_cols <- c("permitseriesshortdesc", "permittypedesc", "permitlinearfeet",
                  "permittotalsqfeet", "permitestimatednumberofcuts",
                  "equipmenttypedesc", "permitpurposecomments",
                  "permitlocationcomments", "pavementshortdesc",
                  "sidewalkshortdesc", "permitteecat", "emergency")

combos <- permits_use %>%
  filter(!scara_fee) %>%
  count(across(all_of(closure_cols)), name = "n_permits") %>%
  arrange(desc(n_permits)) %>%
  mutate(combo_id = row_number(), .before = 1)

message("Unique combinations: ", nrow(combos))

permits_use <- permits_use %>%
  left_join(select(combos, combo_id, all_of(closure_cols)), by = closure_cols)

# =========================================================
# PART 2: LABEL WITH GEMINI
# =========================================================

# Same random sample as the first run
random_ids <- permits_use %>%
  filter(!scara_fee) %>%
  slice_sample(n = N_SAMPLE) %>%
  distinct(combo_id) %>%
  pull(combo_id)

# Plus the most common combinations
top_ids <- combos$combo_id[seq_len(min(TOP_N, nrow(combos)))]

sample_ids <- union(random_ids, top_ids)
message("Random-sample combinations: ", length(random_ids))
message("Total combinations to label: ", length(sample_ids))

fmt <- function(x) {
  x <- as.character(x)
  x <- if_else(is.na(x) | str_trim(x) == "", "not provided", x)
  str_squish(str_trunc(x, MAX_CHARS))
}

to_label <- combos %>%
  filter(combo_id %in% sample_ids) %>%
  mutate(permit_block = glue::glue(
    "ID: {combo_id}
Permit series: {fmt(permitseriesshortdesc)}
Permit type: {fmt(permittypedesc)}
Permittee category: {fmt(permitteecat)}
Emergency permit: {emergency}
Linear feet: {fmt(permitlinearfeet)}
Total square feet: {fmt(permittotalsqfeet)}
Estimated pavement cuts: {fmt(permitestimatednumberofcuts)}
Equipment: {fmt(equipmenttypedesc)}
Pavement notes: {fmt(pavementshortdesc)}
Sidewalk notes: {fmt(sidewalkshortdesc)}
Purpose comments: {fmt(permitpurposecomments)}
Location comments: {fmt(permitlocationcomments)}"
  ))

SYSTEM_PROMPT <- "You are a senior traffic operations supervisor at the NYC Department
of Transportation who coordinates street closures with FDNY EMS dispatch.

For each permit, decide whether the work closes or blocks at least one vehicle
travel lane at any point.
- 1: full street closure, one or more travel lanes blocked, or roadway
  excavation or street opening.
- 0: sidewalk-only work, parking-lane-only use, or no roadway occupancy.

Base each answer only on the permit details given. If the details are too thin
to tell, choose the more likely answer and set confident to false.
Return exactly one result for every permit ID you are given."

closure_type <- type_object(
  results = type_array(
    items = type_object(
      id             = type_integer(description = "The permit ID exactly as given"),
      reason         = type_string(description = "Under 15 words: what in the details points to a closure or not"),
      street_closure = type_integer(description = "1 if at least one travel lane is blocked, otherwise 0"),
      confident      = type_boolean(description = "false if the details were too thin to be sure")
    )
  )
)

make_chat <- function() {
  chat_google_gemini(system_prompt = SYSTEM_PROMPT, model = MODEL,
                     params = params(temperature = 0))
}

label_batch <- function(batch, max_tries = 4) {
  prompt <- paste0("Label each of these ", nrow(batch), " permits.\n\n",
                   paste(batch$permit_block, collapse = "\n---\n"))
  for (i in seq_len(max_tries)) {
    out <- tryCatch(make_chat()$chat_structured(prompt, type = closure_type),
                    error = function(e) e)
    if (!inherits(out, "error")) return(out)
    wait <- SLEEP_SECS * 2^i
    message("  Error: ", conditionMessage(out), " | retrying in ", wait, "s")
    Sys.sleep(wait)
  }
  NULL
}

done_ids <- if (file.exists(LABEL_FILE)) {
  read_csv(LABEL_FILE, show_col_types = FALSE)$combo_id
} else integer(0)

remaining <- to_label %>% filter(!combo_id %in% done_ids)
batches <- split(remaining, ceiling(seq_len(nrow(remaining)) / BATCH_SIZE))
if (!is.null(TEST_BATCHES)) batches <- head(batches, TEST_BATCHES)
message(length(done_ids), " already labeled, ", length(batches), " batches to run")

for (b in seq_along(batches)) {
  batch <- batches[[b]]
  message("Batch ", b, " of ", length(batches))
  
  out <- label_batch(batch)
  if (is.null(out)) {
    message("Stopping Gemini after repeated errors (likely the daily quota). ",
            "Rerun after 3am ET to continue.")
    break
  }
  
  res_raw <- if (is.data.frame(out$results)) out$results else bind_rows(out$results)
  
  res <- as_tibble(res_raw) %>%
    transmute(combo_id = as.integer(id),
              street_closure = as.integer(street_closure),
              confident, reason) %>%
    filter(combo_id %in% batch$combo_id, street_closure %in% c(0L, 1L)) %>%
    distinct(combo_id, .keep_all = TRUE)
  
  # >>> WRITES FILE <<< appends new labels only; KEEP this line (needed to resume)
  write_csv(res, LABEL_FILE, append = file.exists(LABEL_FILE))
  message("  Saved ", nrow(res), " of ", nrow(batch))
  
  Sys.sleep(SLEEP_SECS)
}

labels <- read_csv(LABEL_FILE, show_col_types = FALSE) %>%
  distinct(combo_id, .keep_all = TRUE)

message("Gemini labels available: ", nrow(labels))
print(count(labels, street_closure, confident))

# 100 labeled permits to check by hand: View(handcheck)
handcheck <- labels %>%
  left_join(combos, by = "combo_id") %>%
  slice_sample(n = min(100, nrow(labels)))

# =========================================================
# PART 3: TRAIN CLASSIFIERS ON GEMINI'S LABELS
# =========================================================

kw <- function(x, pattern) as.integer(str_detect(coalesce(x, ""), pattern))

feats <- combos %>%
  mutate(
    text = paste(coalesce(permitpurposecomments, ""),
                 coalesce(permitlocationcomments, "")),
    across(c(permitseriesshortdesc, permittypedesc, permitteecat,
             pavementshortdesc, sidewalkshortdesc, equipmenttypedesc),
           ~ fct_lump_n(fct_na_value_to_level(factor(.x), "none"), n = 30)),
    emergency = as.integer(emergency),
    log_lf    = log1p(coalesce(permitlinearfeet, 0)),
    log_sqft  = log1p(coalesce(permittotalsqfeet, 0)),
    log_cuts  = log1p(coalesce(permitestimatednumberofcuts, 0)),
    kw_close  = kw(text, "clos|detour|lane|flag"),
    kw_dig    = kw(text, "excavat|opening|trench|cut|main|sewer"),
    kw_side   = kw(text, "sidewalk|curb|shed|scaffold"),
    kw_crane  = kw(text, "crane|hoist|lift"),
    kw_park   = kw(text, "parking|container|dumpster")
  ) %>%
  select(combo_id, permitseriesshortdesc, permittypedesc, permitteecat,
         pavementshortdesc, sidewalkshortdesc, equipmenttypedesc,
         emergency, log_lf, log_sqft, log_cuts, starts_with("kw_"))

train_all <- feats %>%
  inner_join(select(labels, combo_id, street_closure), by = "combo_id")

# Test on random-sample combinations outside the top 100k (the rare tail,
# which is where the classifier will be used)
test_ids <- setdiff(intersect(random_ids, train_all$combo_id), top_ids)
train <- filter(train_all, !combo_id %in% test_ids)
test  <- filter(train_all,  combo_id %in% test_ids)
message("Training rows: ", nrow(train), " | Test rows: ", nrow(test))

# Baseline: always guess the most common label
message("Baseline accuracy (always guess majority): ",
        round(max(mean(test$street_closure), 1 - mean(test$street_closure)), 3))

# ---- Model 1: logistic regression ----
fit_glm <- glm(street_closure ~ ., data = select(train, -combo_id), family = binomial)
pred_glm_test <- as.integer(predict(fit_glm, test, type = "response") >= 0.5)

# ---- Model 2: random forest ----
fit_rf <- ranger(street_closure ~ .,
                 data = mutate(select(train, -combo_id),
                               street_closure = factor(street_closure)),
                 num.trees = 500, importance = "impurity", seed = 2026)
pred_rf_test <- as.integer(as.character(
  predict(fit_rf, select(test, -combo_id, -street_closure))$predictions))

# ---- Model 3: TF-IDF + lasso ----
sw <- setdiff(stopwords::stopwords("en"), c("no", "not", "nor"))

clean_tokenizer <- function(x) {
  lapply(word_tokenizer(x), function(tok) {
    tok <- tok[!tok %in% sw]
    wordStem(tok, language = "en")
  })
}

texts <- str_to_lower(paste(coalesce(combos$permitpurposecomments, ""),
                            coalesce(combos$permitlocationcomments, "")))

it     <- itoken(texts, tokenizer = clean_tokenizer, ids = combos$combo_id,
                 progressbar = FALSE)
vocab  <- create_vocabulary(it, ngram = c(1L, 2L)) %>%
  prune_vocabulary(term_count_min = 20, doc_proportion_max = 0.5)
X_text <- fit_transform(create_dtm(it, vocab_vectorizer(vocab)), TfIdf$new())

X_struct <- sparse.model.matrix(~ . - 1, data = select(feats, -combo_id))
X_all    <- cbind(X_text, X_struct)

idx_train <- match(train$combo_id, combos$combo_id)
idx_test  <- match(test$combo_id,  combos$combo_id)

fit_lasso <- cv.glmnet(X_all[idx_train, ], train$street_closure,
                       family = "binomial", alpha = 1,
                       type.measure = "class", nfolds = 5)
pred_lasso_test <- as.integer(predict(fit_lasso, X_all[idx_test, ],
                                      s = "lambda.min", type = "class"))

# ---- Compare on the test set ----
preds <- list(logistic      = pred_glm_test,
              random_forest = pred_rf_test,
              tfidf_lasso   = pred_lasso_test)
y <- test$street_closure

results <- imap_dfr(preds, \(p, m) tibble(
  model             = m,
  accuracy          = mean(p == y),
  balanced_accuracy = mean(c(mean(p[y == 1] == 1), mean(p[y == 0] == 0))),
  precision         = sum(p == 1 & y == 1) / sum(p == 1),
  recall            = sum(p == 1 & y == 1) / sum(y == 1),
  specificity       = sum(p == 0 & y == 0) / sum(y == 0),
  n_test            = length(y)
)) |>
  mutate(f1 = 2 * precision * recall / (precision + recall),
         across(where(is.double), \(x) round(x, 3)))

print(results)

# Confusion table for every model
iwalk(preds, \(p, m) {
  message("\nConfusion table: ", m)
  print(table(predicted = p, gemini = y))
})

err_by_type <- imap_dfr(preds, \(p, m)
                        test |>
                          mutate(pred = p) |>
                          filter(pred != street_closure) |>
                          left_join(select(combos, combo_id, permittypedesc), by = "combo_id",
                                    suffix = c("", "_raw")) |>
                          count(error = if_else(pred == 1, "false_pos", "false_neg"),
                                permittypedesc_raw, sort = TRUE) |>
                          mutate(model = m, .before = 1)
)

# Top 15 per model
err_by_type |>
  group_by(model) |>
  slice_max(n, n = 15, with_ties = FALSE) |>
  print(n = 50)

# Save for the writeup
write_csv(err_by_type, "data/closure_errors_by_type.csv")

best <- results$model[which.max(results$balanced_accuracy)]
message("Best model: ", best)
best_pred <- preds[[best]]

# Save for the writeup
write_csv(results, "data/closure_model_comparison.csv")

# Top words from the lasso, for the write-up: View(top_terms)
lasso_coefs <- coef(fit_lasso, s = "lambda.min")
top_terms <- tibble(term = rownames(lasso_coefs), coef = as.numeric(lasso_coefs)) %>%
  filter(coef != 0, term != "(Intercept)") %>%
  arrange(desc(coef))

write_csv(top_terms, "data/lasso_top_terms.csv")

# =========================================================
# PART 4: LABEL ALL PERMITS
# =========================================================

feats$street_closure_pred <- switch(best,
                                    logistic      = as.integer(predict(fit_glm, feats, type = "response") >= 0.5),
                                    random_forest = as.integer(as.character(
                                      predict(fit_rf, select(feats, -combo_id))$predictions)),
                                    tfidf_lasso   = as.integer(predict(fit_lasso, X_all, s = "lambda.min", type = "class"))
)

permits_final <- permits_use %>%
  left_join(select(feats, combo_id, street_closure_pred), by = "combo_id") %>%
  left_join(select(labels, combo_id, street_closure_llm = street_closure), by = "combo_id") %>%
  mutate(
    street_closure = case_when(
      scara_fee                  ~ 0L,
      !is.na(street_closure_llm) ~ street_closure_llm,
      TRUE                       ~ street_closure_pred
    ),
    closure_source = case_when(
      scara_fee                  ~ "scara_rule",
      !is.na(street_closure_llm) ~ "gemini",
      TRUE                       ~ best
    )
  ) %>%
  select(-street_closure_pred, -street_closure_llm)

print(count(permits_final, street_closure))
print(count(permits_final, closure_source))

# >>> WRITES FILE <<< overwrites the final output; comment out after it runs if you want
write_csv(permits_final, FINAL_FILE)
message("Saved ", FINAL_FILE)
