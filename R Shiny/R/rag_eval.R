#####################################################################
# R Shiny / R/rag_eval.R
# Evaluation of the RAG feature
#
# The assignment asks for two or more evaluation statistics. We report five,
# split into the two halves of RAG:
#
#   RETRIEVAL (did we find the right chunk?)
#     1. Hit Rate @ k  - share of questions where a chunk from the correct
#                        knowledge-base document is in the top k results
#     2. MRR           - Mean Reciprocal Rank: 1/rank of the first correct
#                        chunk (1 = always first, 0.5 = usually second ...)
#
#   GENERATION (is the answer right and grounded?)
#     3. Key-fact recall  - share of the expected facts (numbers / phrases from
#                           the analysis) that appear in the answer
#     4. Faithfulness     - share of the numbers quoted in the answer that
#                           actually appear in the retrieved chunks (a
#                           hallucination check: invented numbers score low)
#     5. Out-of-scope refusal - for questions the project never analyzed,
#                           does the bot say so instead of making something up?
#   plus mean response time.
#
# The expected facts are built from data/app_data.rds, so the test set stays
# in sync with the analysis if the data prep is re-run.
#####################################################################

fmt_pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
fmt_usd <- function(x) sprintf("$%.2f", x)

build_eval_set <- function(app) {
  wk <- app$by_weekend
  rt <- app$by_rate
  db <- app$by_distance
  mm <- app$model$metrics
  rr <- function(g, col = "mean_tip_pct") rt[[col]][rt$rate_group == g]

  data.frame(
    question = c(
      "What is the RMSE and MAE of the prediction model?",
      "Do riders tip more on weekdays or weekends?",
      "Which rate type has the lowest tip percentage?",
      "Why do short trips have a higher tip percentage?",
      "What percent of the fare does the average rider tip?",
      "Why were cash trips excluded from the analysis?",
      "Which predictors are in the linear regression model?",
      "Is there a multicollinearity problem in the model?",
      "Were any outliers removed from the model?",
      "Does the number of passengers affect tipping?",
      "How much does each extra dollar of fare add to the tip?",
      "What statistical test was used to compare rate types?",
      "What time window and year does the project study?",
      "How many trips are in the cleaned data?",
      "Where does the model make its biggest errors?",
      "Which NYC borough tips the most?",
      "How did tipping change during the COVID-19 pandemic?"
    ),
    relevant_doc = c(
      "model_performance.md", "insight_1_weekday_vs_weekend.md", "insight_2_rate_type.md",
      "insight_3_distance_tip_floor.md", "key_findings_summary.md", "project_overview.md",
      "model_specification.md", "model_assumptions_and_outliers.md",
      "model_assumptions_and_outliers.md", "other_angles_explored.md",
      "model_specification.md", "insight_2_rate_type.md", "project_overview.md",
      "data_and_cleaning.md", "model_performance.md",
      NA, NA
    ),
    key_facts = c(
      paste(sprintf("%.3f", mm$rmse), sprintf("%.3f", mm$mae), sep = ";"),
      paste(fmt_pct(wk$mean_tip_pct[!wk$is_weekend], 2), fmt_pct(wk$mean_tip_pct[wk$is_weekend], 2), "weekday", sep = ";"),
      paste("negotiated", fmt_pct(rr("Negotiated")), sep = ";"),
      paste("round|flat|minimum|whole-dollar", fmt_pct(db$mean_tip_pct[1]), sep = ";"),
      fmt_pct(app$overall$mean_tip_pct),
      "cash;0|zero|never recorded",
      "fare;distance;weekend;rate",
      "VIF|variance inflation;fare;distance",
      "retained|kept|not removed|no outliers were removed",
      "eta|negligible|tiny|small",
      fmt_usd(app$model$coefficients[["fare_amount"]]),
      "Kruskal",
      "2012;10|10:00;2",
      format(app$counts$n_clean, big.mark = ","),
      "negotiated|Newark|long|20",
      "", ""
    ),
    out_of_scope = c(rep(FALSE, 15), TRUE, TRUE),
    stringsAsFactors = FALSE
  )
}

# Pull every number out of a string ("$2.32", "20.37%", "1,975,462" -> 2.32, 20.37, 1975462)
extract_numbers <- function(x) {
  m <- regmatches(x, gregexpr("[0-9][0-9,]*\\.?[0-9]*", x))[[1]]
  m <- gsub(",", "", m); m <- sub("\\.$", "", m)
  as.numeric(m[nzchar(m)])
}

fact_recall <- function(answer, key_facts) {
  facts <- strsplit(key_facts, ";", fixed = TRUE)[[1]]
  facts <- facts[nzchar(facts)]
  if (!length(facts)) return(NA_real_)
  a <- tolower(answer)
  hits <- vapply(facts, function(f) {
    alts <- strsplit(tolower(f), "|", fixed = TRUE)[[1]]
    any(vapply(alts, function(z) grepl(z, a, fixed = TRUE), logical(1)))
  }, logical(1))
  mean(hits)
}

faithfulness <- function(answer, context, question = "") {
  # numbers that appear in the answer, minus ones the user typed themselves
  # and citation chunk numbers like "Chunk 3"
  # drop citation tags like [insight_2_rate_type.md, Chunk 1] before counting
  a <- gsub("\\[[^]]*\\]", "", answer)
  a <- gsub("[A-Za-z0-9_]+\\.md", "", a)
  a <- gsub("[Cc]hunk [0-9]+", "", a)
  nums <- setdiff(extract_numbers(a), extract_numbers(question))
  if (!length(nums)) return(NA_real_)
  ctx <- extract_numbers(context)
  mean(vapply(nums, function(n) any(abs(ctx - n) < 1e-6), logical(1)))
}

is_refusal <- function(answer) {
  grepl("did not|does not|doesn't|didn't|not analy|no information|not contain|not covered|not include|cannot|can't|isn't|is not",
        tolower(answer))
}

# use_llm = FALSE scores retrieval only (fast, used by the app's button)
run_rag_eval <- function(rag, app, top_k = 3, use_llm = TRUE, progress = NULL) {
  es <- build_eval_set(app)
  rows <- lapply(seq_len(nrow(es)), function(i) {
    if (!is.null(progress)) progress(i, nrow(es))
    q   <- es$question[i]
    res <- answer_question(rag, q, top_k = top_k, mode = if (use_llm) "llm" else "retrieval")
    ret <- res$retrieved
    rank <- if (is.na(es$relevant_doc[i])) NA else match(es$relevant_doc[i], ret$file_name)
    context <- paste(ret$text, collapse = " ")
    data.frame(
      question      = q,
      relevant_doc  = es$relevant_doc[i],
      top_doc       = ret$file_name[1],
      top_similarity = ret$similarity[1],
      hit           = if (es$out_of_scope[i]) NA else !is.na(rank),
      reciprocal_rank = if (es$out_of_scope[i]) NA else ifelse(is.na(rank), 0, 1 / rank),
      fact_recall   = if (use_llm && !es$out_of_scope[i]) fact_recall(res$answer, es$key_facts[i]) else NA,
      faithfulness  = if (use_llm && !es$out_of_scope[i]) faithfulness(res$answer, context, q) else NA,
      refused       = if (use_llm && es$out_of_scope[i]) is_refusal(res$answer) else NA,
      out_of_scope  = es$out_of_scope[i],
      latency_sec   = res$latency_sec,
      mode          = res$mode,
      answer        = res$answer,
      stringsAsFactors = FALSE
    )
  })
  per_q <- do.call(rbind, rows)

  summary <- data.frame(
    metric = c(paste0("Hit Rate @ ", top_k), "Mean Reciprocal Rank", "Key-fact recall",
               "Faithfulness (numbers grounded)", "Out-of-scope refusal rate", "Mean response time (s)"),
    value  = c(mean(per_q$hit, na.rm = TRUE), mean(per_q$reciprocal_rank, na.rm = TRUE),
               mean(per_q$fact_recall, na.rm = TRUE), mean(per_q$faithfulness, na.rm = TRUE),
               mean(per_q$refused, na.rm = TRUE), mean(per_q$latency_sec)),
    stage  = c("Retrieval", "Retrieval", "Generation", "Generation", "Generation", "System"),
    stringsAsFactors = FALSE
  )
  summary$value[is.nan(summary$value)] <- NA

  list(per_question = per_q, summary = summary, backend = rag$backend,
       llm = if (use_llm) LLM_MODEL else NA, top_k = top_k,
       chunk_size = rag$chunk_size, n_chunks = nrow(rag$chunks), run_at = Sys.time())
}

## ---- Choosing the retrieval method ------------------------------------------------
# Ten extra questions worded DIFFERENTLY from the knowledge base (synonyms,
# casual phrasing). They were never used to build or tune anything, so they
# test whether retrieval works when a user doesn't use the report's words.
build_reworded_set <- function() {
  data.frame(
    question = c(
      "Do people leave less gratuity on Saturdays and Sundays?",
      "How far off are the tip predictions on average?",
      "Why do riders on airport or haggled fares tip less?",
      "Is a quick hop across town tipped more generously?",
      "Why did you drop people who paid with cash?",
      "Did you throw away any extreme data points?",
      "Do bigger groups of riders tip differently?",
      "Which variables go into the regression?",
      "Are distance and fare too correlated to use together?",
      "Did tipping change in the fall after the fare hike?"),
    relevant_doc = c(
      "insight_1_weekday_vs_weekend.md", "model_performance.md", "insight_2_rate_type.md",
      "insight_3_distance_tip_floor.md", "project_overview.md", "model_assumptions_and_outliers.md",
      "other_angles_explored.md", "model_specification.md", "model_assumptions_and_outliers.md",
      "other_angles_explored.md"),
    stringsAsFactors = FALSE)
}

# Retrieval-only Hit Rate @ k and MRR for one RAG object on one question set
retrieval_scores <- function(rag, questions, docs, k = 3) {
  rr <- vapply(seq_along(questions), function(i) {
    r <- match(docs[i], retrieve(rag, questions[i], top_k = k)$file_name)
    if (is.na(r)) 0 else 1 / r
  }, numeric(1))
  c(hit_rate = mean(rr > 0), mrr = mean(rr))
}

compare_retrieval_methods <- function(folder_path, app, k = 3) {
  es <- build_eval_set(app); es <- es[!es$out_of_scope, ]
  rw <- build_reworded_set()
  methods <- c("TF-IDF only" = "tfidf", "MiniLM only" = "ollama", "Hybrid 50/50" = "hybrid")
  do.call(rbind, lapply(names(methods), function(m) {
    rag <- build_rag(folder_path, backend = methods[[m]])
    a <- retrieval_scores(rag, es$question, es$relevant_doc, k)
    b <- retrieval_scores(rag, rw$question, rw$relevant_doc, k)
    data.frame(method = m,
               question_set = c("Report wording (15)", "Reworded (10)"),
               hit_rate = c(a[["hit_rate"]], b[["hit_rate"]]),
               mrr = c(a[["mrr"]], b[["mrr"]]))
  }))
}
