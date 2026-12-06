#####################################################################
# R Shiny / R/rag.R
# Retrieval-Augmented Generation (RAG) in R
#
# This is an R port of the pipeline we built in class
# (Python/Armstrong_Unit12_FLS.ipynb). Same five steps, same names,
# same defaults:
#
#   Notebook (Python)                     This file (R)
#   -----------------------------------   ---------------------------------
#   Step 1  read_pdfs(folder_path)        read_documents(folder_path)
#   Step 2  chunk_text(text, 100)         chunk_text(text, chunk_size = 100)
#           (nltk sent_tokenize)          (tokenizers::tokenize_sentences)
#   Step 3  create_embeddings(...)        create_embeddings(...)
#           all-MiniLM-L6-v2, mean pool   HYBRID: the same all-MiniLM-L6-v2
#                                         (via Ollama "all-minilm") averaged
#                                         50/50 with a TF-IDF embedding built
#                                         in R. TF-IDF alone if no Ollama.
#   Step 4  index_embeddings()            index_embeddings()
#           faiss.IndexFlatL2             flat (brute-force) L2 index
#   Step 5  answer_question(..., top_k=3) answer_question(..., top_k = 3)
#           GODEL seq2seq generator       Llama 3.1 8B via local Ollama;
#                                         if no LLM is running, returns the
#                                         notebook's Part 1 style
#                                         "Answer: <chunks>  Sources: [...]"
#
# Nothing here calls a paid API — everything runs on this laptop.
#####################################################################

# httr2 handles the HTTP calls to Ollama (used as httr2::).
# jsonlite is used via jsonlite:: (not attached, so it cannot mask shiny::validate)
library(tokenizers)
library(SnowballC)

OLLAMA_URL      <- Sys.getenv("OLLAMA_URL", "http://localhost:11434")
LLM_MODEL       <- Sys.getenv("RAG_LLM_MODEL", "llama3.1:8b")
EMBED_MODEL     <- Sys.getenv("RAG_EMBED_MODEL", "all-minilm")   # = all-MiniLM-L6-v2
# Hybrid search weight on TF-IDF (1 - weight goes to MiniLM). An even 50/50
# split was chosen without tuning; on 10 held-out reworded questions it beat
# either method alone (see README / RAG evaluation page).
HYBRID_WEIGHT   <- as.numeric(Sys.getenv("RAG_HYBRID_WEIGHT", "0.5"))

## ---- Ollama helpers -------------------------------------------------------

# Returns the list of locally installed Ollama models, or NULL if the
# Ollama server isn't running.
ollama_models <- function() {
  resp <- tryCatch(
    httr2::request(paste0(OLLAMA_URL, "/api/tags")) |>
      httr2::req_timeout(2) |>
      httr2::req_perform(),
    error = function(e) NULL
  )
  if (is.null(resp)) return(NULL)
  vapply(httr2::resp_body_json(resp)$models, function(m) m$name, character(1))
}

has_model <- function(models, name) {
  !is.null(models) && any(models == name | sub(":latest$", "", models) == name)
}

## ---- Step 1: Read documents -------------------------------------------------
# The notebook read PDFs from Google Drive. Our knowledge base is a folder of
# markdown files written from the analysis results (01_build_knowledge_base.R),
# so we read .md / .txt files instead. Returns a list of (file_name, text).
read_documents <- function(folder_path) {
  files <- list.files(folder_path, pattern = "\\.(md|txt)$", full.names = TRUE)
  lapply(files, function(f) {
    list(file_name = basename(f),
         text = paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  })
}

# Light markdown cleanup so tables / headings / bullets read as sentences.
clean_markdown <- function(text) {
  text <- gsub("(?m)^#+\\s*(.*)$", "\\1.", text, perl = TRUE)   # headings -> sentences
  text <- gsub("(?m)^\\s*[-*]\\s+", "", text, perl = TRUE)       # bullets
  text <- gsub("\\*\\*|__|`", "", text)                          # bold / code ticks
  text <- gsub("\\|", " ", text)                                 # table pipes
  text <- gsub("(?m)^[\\s:-]+$", "", text, perl = TRUE)          # table rules
  text <- gsub("\\.\\.", ".", text)
  text <- gsub("[ \t]+", " ", text)
  trimws(text)
}

## ---- Step 2: Chunk text -----------------------------------------------------
# Same greedy algorithm as the notebook: walk sentence by sentence and start
# a new chunk once adding the next sentence would push it past chunk_size words.
chunk_text <- function(text, chunk_size = 100) {
  sentences <- tokenize_sentences(clean_markdown(text))[[1]]
  chunks <- character(0)
  current_chunk <- character(0)
  current_length <- 0

  for (sentence in sentences) {
    words <- strsplit(sentence, "\\s+")[[1]]
    words <- words[nzchar(words)]
    if (current_length + length(words) > chunk_size && current_length > 0) {
      chunks <- c(chunks, paste(current_chunk, collapse = " "))
      current_chunk <- character(0)
      current_length <- 0
    }
    current_chunk <- c(current_chunk, words)
    current_length <- current_length + length(words)
  }
  if (length(current_chunk) > 0) chunks <- c(chunks, paste(current_chunk, collapse = " "))
  chunks
}

## ---- Step 3: Create embeddings ---------------------------------------------

# 3a. Neural embeddings — the same all-MiniLM-L6-v2 model from class,
#     served locally by Ollama (`ollama pull all-minilm`).
embed_ollama <- function(texts, model = EMBED_MODEL) {
  resp <- httr2::request(paste0(OLLAMA_URL, "/api/embed")) |>
    httr2::req_body_json(list(model = model, input = as.list(texts))) |>
    httr2::req_timeout(120) |>
    httr2::req_perform()
  emb <- do.call(rbind, lapply(httr2::resp_body_json(resp)$embeddings, unlist))
  emb
}

# 3b. TF-IDF embeddings — a pure-R fallback so the app always works,
#     even on a machine without Ollama. Words are lower-cased, stop-words
#     removed and stemmed ("tipping" -> "tip"); each chunk becomes a vector
#     of TF-IDF weights over the vocabulary.
tfidf_tokens <- function(text) {
  tokens <- tokenize_words(text, stopwords = stopwords::stopwords("en"), strip_numeric = FALSE)[[1]]
  tokens <- wordStem(tokens, language = "english")
  tokens
}

fit_tfidf <- function(texts) {
  toks  <- lapply(texts, tfidf_tokens)
  vocab <- sort(unique(unlist(toks)))
  df    <- table(factor(unlist(lapply(toks, unique)), levels = vocab))
  idf   <- log((1 + length(texts)) / (1 + as.numeric(df))) + 1
  list(vocab = vocab, idf = setNames(idf, vocab))
}

embed_tfidf <- function(texts, vectorizer) {
  rows <- lapply(texts, function(t) {
    tk <- tfidf_tokens(t)
    tk <- tk[tk %in% vectorizer$vocab]
    v  <- numeric(length(vectorizer$vocab))
    if (length(tk)) {
      tf <- table(tk)
      idx <- match(names(tf), vectorizer$vocab)
      v[idx] <- (1 + log(as.numeric(tf))) * vectorizer$idf[idx]
    }
    v
  })
  do.call(rbind, rows)
}

# L2-normalise rows so that L2 distance ranks exactly like cosine similarity
# (||a-b||^2 = 2 - 2cos for unit vectors).
l2_normalize <- function(m) {
  n <- sqrt(rowSums(m^2)); n[n == 0] <- 1
  m / n
}

create_embeddings <- function(text_chunks, backend = c("auto", "ollama", "tfidf"),
                              vectorizer = NULL) {
  backend <- match.arg(backend)
  if (backend == "auto") {
    backend <- if (has_model(ollama_models(), EMBED_MODEL)) "ollama" else "tfidf"
  }
  if (backend == "ollama") {
    emb <- embed_ollama(text_chunks)
  } else {
    if (is.null(vectorizer)) vectorizer <- fit_tfidf(text_chunks)
    emb <- embed_tfidf(text_chunks, vectorizer)
  }
  list(embeddings = l2_normalize(emb), backend = backend, vectorizer = vectorizer)
}

## ---- Step 4: Index embeddings ----------------------------------------------
# faiss.IndexFlatL2 is an exact (brute-force) L2 search. With a few hundred
# chunks, R can do that directly in a fraction of a millisecond.
index_embeddings <- function(embeddings) {
  list(vectors = embeddings, dim = ncol(embeddings), ntotal = nrow(embeddings))
}

search_index <- function(index, query_vec, k = 3) {
  d2 <- rowSums((index$vectors - matrix(query_vec, nrow(index$vectors),
                                        index$dim, byrow = TRUE))^2)
  ord <- order(d2)[seq_len(min(k, index$ntotal))]
  list(indices = ord, distances = sqrt(d2[ord]))
}

## ---- Build the whole RAG object (Steps 1-4) ---------------------------------
build_rag <- function(folder_path, chunk_size = 100, backend = "auto") {
  docs <- read_documents(folder_path)

  # chunk_mapping keeps (file_name, chunks) exactly like the notebook,
  # plus a flat table so a search index maps straight back to its source.
  chunk_mapping <- lapply(docs, function(d) list(file_name = d$file_name,
                                                 chunks = chunk_text(d$text, chunk_size)))
  chunk_tbl <- do.call(rbind, lapply(chunk_mapping, function(m) {
    data.frame(file_name = m$file_name, chunk_id = seq_along(m$chunks) - 1,
               text = m$chunks, stringsAsFactors = FALSE)
  }))

  # Small upgrade over the notebook: each chunk is embedded together with its
  # document title ("Insight 2: tipping depends on the rate type ..."), so a
  # chunk that only says "Interpretation ..." still knows what it is about.
  # The title is used for search only; the stored chunk text is unchanged.
  titles <- vapply(docs, function(d) {
    h <- grep("^#\\s", strsplit(d$text, "\n")[[1]], value = TRUE)[1]
    if (is.na(h)) d$file_name else sub("^#\\s*", "", h)
  }, character(1))
  chunk_tbl$doc_title <- titles[match(chunk_tbl$file_name, vapply(docs, `[[`, "", "file_name"))]

  embed_text <- paste(chunk_tbl$doc_title, chunk_tbl$text, sep = ". ")
  if (backend == "auto") {
    backend <- if (has_model(ollama_models(), EMBED_MODEL)) "hybrid" else "tfidf"
  }

  if (backend == "hybrid") {
    # Hybrid retrieval: two flat L2 indexes over the same chunks, one with
    # TF-IDF (exact words: "negotiated", "RMSE", "Kruskal") and one with
    # MiniLM (meaning: "gratuity" ~ "tip"). Scores are averaged at query time.
    tf <- create_embeddings(embed_text, backend = "tfidf")
    nn <- create_embeddings(embed_text, backend = "ollama")
    return(list(chunks = chunk_tbl, backend = "hybrid",
                index = index_embeddings(tf$embeddings),        # TF-IDF index
                index_dense = index_embeddings(nn$embeddings),  # MiniLM index
                vectorizer = tf$vectorizer, hybrid_weight = HYBRID_WEIGHT,
                chunk_size = chunk_size, n_docs = length(docs), built_at = Sys.time()))
  }

  emb   <- create_embeddings(embed_text, backend = backend)
  index <- index_embeddings(emb$embeddings)

  list(chunks = chunk_tbl, index = index, backend = emb$backend,
       vectorizer = emb$vectorizer, chunk_size = chunk_size,
       n_docs = length(docs), built_at = Sys.time())
}

embed_query <- function(rag, question) {
  if (rag$backend == "ollama") {
    l2_normalize(embed_ollama(question))[1, ]
  } else {
    l2_normalize(embed_tfidf(question, rag$vectorizer))[1, ]
  }
}

retrieve <- function(rag, question, top_k = 3) {
  if (identical(rag$backend, "hybrid")) {
    # Search BOTH indexes over all chunks, turn each L2 distance into a cosine
    # similarity (unit vectors: cos = 1 - d^2/2), and average the two.
    n  <- rag$index$ntotal
    ht <- search_index(rag$index, l2_normalize(embed_tfidf(question, rag$vectorizer))[1, ], k = n)
    hd <- search_index(rag$index_dense, l2_normalize(embed_ollama(question))[1, ], k = n)
    cos_t <- numeric(n); cos_t[ht$indices] <- 1 - ht$distances^2 / 2
    cos_d <- numeric(n); cos_d[hd$indices] <- 1 - hd$distances^2 / 2
    w   <- rag$hybrid_weight
    sim <- w * cos_t + (1 - w) * cos_d
    ord <- order(-sim)[seq_len(min(top_k, n))]
    out <- rag$chunks[ord, ]
    out$similarity <- sim[ord]
    out$distance   <- sqrt(pmax(0, 2 - 2 * sim[ord]))   # equivalent L2 for display
    out$sim_tfidf  <- cos_t[ord]
    out$sim_minilm <- cos_d[ord]
    out$rank       <- seq_len(nrow(out))
    rownames(out) <- NULL
    return(out)
  }
  q   <- embed_query(rag, question)
  hit <- search_index(rag$index, q, k = top_k)
  out <- rag$chunks[hit$indices, ]
  out$distance   <- hit$distances
  out$similarity <- 1 - hit$distances^2 / 2      # cosine, from unit-vector L2
  out$rank       <- seq_len(nrow(out))
  rownames(out) <- NULL
  out
}

## ---- Step 5: Answer questions -----------------------------------------------

build_prompt <- function(question, retrieved) {
  context <- paste0("[", retrieved$file_name, ", Chunk ", retrieved$chunk_id, "] ",
                    retrieved$text, collapse = "\n\n")
  system <- paste(
    "You are the analyst who built a study of tipping in NYC Yellow Taxis",
    "(2012, credit-card trips, 10 AM-2 PM pickups). Answer the user's question",
    "using ONLY the project knowledge provided. Quote the exact numbers from it.",
    "Never state a number that does not appear in the project knowledge.",
    "If the question asks why, give the explanation the knowledge offers, not just the numbers.",
    "If the knowledge does not contain the answer, say that the project did not",
    "analyze it. Keep answers to 2-5 sentences, plain English, no preamble.",
    "End with the source tags you used in square brackets, e.g. [model_performance.md, Chunk 0]."
  )
  user <- paste0("Project knowledge:\n", context, "\n\nQuestion: ", question)
  list(system = system, user = user)
}

generate_ollama <- function(prompt, model = LLM_MODEL) {
  resp <- httr2::request(paste0(OLLAMA_URL, "/api/chat")) |>
    httr2::req_body_json(list(
      model = model, stream = FALSE,
      options = list(temperature = 0, num_ctx = 4096),
      messages = list(
        list(role = "system", content = prompt$system),
        list(role = "user",   content = prompt$user)
      )
    )) |>
    httr2::req_timeout(180) |>
    httr2::req_perform()
  httr2::resp_body_json(resp)$message$content
}

# Grounding check shown next to every answer: which numbers in the answer
# can NOT be found in the retrieved passages? (citation tags are ignored)
answer_numbers <- function(x) {
  x <- gsub("\\[[^]]*\\]", "", x); x <- gsub("[A-Za-z0-9_]+\\.md", "", x)
  x <- gsub("[Cc]hunk [0-9]+", "", x)
  m <- regmatches(x, gregexpr("[0-9][0-9,]*\\.?[0-9]*", x))[[1]]
  m <- sub("\\.$", "", gsub(",", "", m))
  as.numeric(m[nzchar(m)])
}
ungrounded_numbers <- function(answer, context, question = "") {
  nums <- setdiff(answer_numbers(answer), answer_numbers(question))
  ctx  <- answer_numbers(context)
  # count spelled-out numbers in the sources too ("four hours" grounds "4 hours")
  words <- c(one = 1, two = 2, three = 3, four = 4, five = 5, six = 6, seven = 7,
             eight = 8, nine = 9, ten = 10, eleven = 11, twelve = 12)
  found <- names(words)[vapply(names(words), function(w) grepl(paste0("\\b", w, "\\b"), tolower(context)), logical(1))]
  ctx  <- c(ctx, words[found])
  nums[!vapply(nums, function(n) any(abs(ctx - n) < 1e-6), logical(1))]
}

# Mirrors the notebook's answer_question(question, ..., top_k = 3).
# mode = "auto"      -> use the LLM if Ollama + model are available
# mode = "llm"       -> force the LLM
# mode = "retrieval" -> notebook Part 1: return the retrieved chunks themselves
answer_question <- function(rag, question, top_k = 3, mode = c("auto", "llm", "retrieval")) {
  mode <- match.arg(mode)
  t0 <- Sys.time()
  retrieved <- retrieve(rag, question, top_k)
  sources <- paste0(retrieved$file_name, ", Chunk ", retrieved$chunk_id)

  use_llm <- switch(mode, retrieval = FALSE, llm = TRUE,
                    auto = has_model(ollama_models(), LLM_MODEL))
  answer <- NULL
  if (use_llm) {
    answer <- tryCatch(generate_ollama(build_prompt(question, retrieved)),
                       error = function(e) NULL)
  }
  used <- if (!is.null(answer)) "llm" else "retrieval"
  if (is.null(answer)) {
    combined_text <- paste(retrieved$text, collapse = " ")
    answer <- combined_text
  }

  ungrounded <- if (used == "llm") ungrounded_numbers(answer, paste(retrieved$text, collapse = " "), question) else numeric(0)

  list(question = question, answer = answer, retrieved = retrieved,
       sources = sources, mode = used, ungrounded = ungrounded,
       model = if (used == "llm") LLM_MODEL else NA_character_,
       latency_sec = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

# Cache the built index next to the knowledge base; rebuild if any document
# changes or the embedding backend changes.
load_or_build_rag <- function(folder_path, cache_file, chunk_size = 100) {
  files <- list.files(folder_path, pattern = "\\.(md|txt)$", full.names = TRUE)
  sig   <- paste(basename(files), file.mtime(files), file.size(files), collapse = "|")
  want_backend <- if (has_model(ollama_models(), EMBED_MODEL)) "hybrid" else "tfidf"
  if (file.exists(cache_file)) {
    cached <- readRDS(cache_file)
    if (identical(cached$signature, sig) && identical(cached$backend, want_backend) &&
        identical(cached$chunk_size, chunk_size)) return(cached)
  }
  rag <- build_rag(folder_path, chunk_size, backend = want_backend)
  rag$signature <- sig
  saveRDS(rag, cache_file)
  rag
}
