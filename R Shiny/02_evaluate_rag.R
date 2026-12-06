#####################################################################
# DS 6306 Final Project — Predicting NYC Yellow Taxi Tips
# R Shiny / 02_evaluate_rag.R
#
# PURPOSE
#   Scores the RAG feature on a 17-question test set (15 answerable,
#   2 out-of-scope) and saves the results the app shows on its
#   "RAG Evaluation" page: data/rag_eval_results.rds
#
#   Requires Ollama running with llama3.1:8b for the generation metrics and
#   all-minilm for hybrid retrieval (`ollama serve` in a terminal;
#   `ollama pull all-minilm` once). Takes ~3-4 minutes.
#
# HOW TO RUN (from the "R Shiny" folder):
#   source("02_evaluate_rag.R")
#####################################################################

source("R/rag.R")
source("R/rag_eval.R")

app <- readRDS("data/app_data.rds")
rag <- load_or_build_rag("knowledge_base", "data/rag_index.rds")
cat("Embedding backend:", rag$backend, "|", nrow(rag$chunks), "chunks\n")

use_llm <- has_model(ollama_models(), LLM_MODEL)
if (!use_llm) message("Ollama / ", LLM_MODEL, " not available - scoring retrieval only.")

eval_res <- run_rag_eval(rag, app, top_k = 3, use_llm = use_llm,
                         progress = function(i, n) cat(sprintf("  question %d/%d\n", i, n)))

# Retrieval sensitivity: how does Hit Rate / MRR change with k?
eval_res$k_curve <- do.call(rbind, lapply(1:5, function(k) {
  r <- run_rag_eval(rag, app, top_k = k, use_llm = FALSE)
  data.frame(k = k, hit_rate = r$summary$value[1], mrr = r$summary$value[2])
}))

# Which retrieval method? TF-IDF vs MiniLM vs hybrid, on the 15 test questions
# and on 10 held-out reworded questions (needs Ollama + all-minilm).
if (has_model(ollama_models(), EMBED_MODEL)) {
  eval_res$method_compare <- compare_retrieval_methods("knowledge_base", app, k = 3)
  print(eval_res$method_compare)
}

saveRDS(eval_res, "data/rag_eval_results.rds")
print(eval_res$summary)
print(eval_res$per_question[, c("question", "top_doc", "hit", "reciprocal_rank",
                                "fact_recall", "faithfulness", "refused")])
