# =====================================================================
# Shapes and Sounds: analysis
#
# HOW TO USE
#   1. In your Google Sheet, open the Responses tab and choose
#      File > Download > Comma Separated Values (.csv).
#   2. Rename the file to responses.csv and put it next to this script.
#   3. In RStudio: Session > Set Working Directory > To Source File Location,
#      then click Source.
#   Results print in the Console. Graphs and tables go in the results folder.
#
# First time only, run this in the Console:  install.packages("ggplot2")
#
# QUESTIONS ANSWERED
#   1. Agreement: do people match the same words to the same shapes?
#   2. Order:     did the on-screen order of shapes or words affect answers?
#   3. First:     do people place kiki and bouba first?
#   4. Switching: do people change their answers?
#   5. Time:      how long do people take?
# =====================================================================

# ---------- SETTINGS: the part you may want to edit ----------
data_file     <- "responses.csv"
output_folder <- "results"
study_version <- "line_drawings_v1"   # only analyze this version
drop_repeats  <- TRUE                 # skip browsers that already took the study
exclude_ids   <- c()                  # test responses, e.g. c("ztx9k7h56u", "abc123")
n_simulations <- 5000                 # more = more precise p-values, but slower
set.seed(2026)                        # keeps the simulated p-values repeatable

# Each word's expected shape has the same name (kiki goes with kiki, and so on).
items <- c("kiki", "bouba", "gloosh", "vrit")

if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop('Please run this first: install.packages("ggplot2")')
}
library(ggplot2)

# ---------- 1. Load and check the data ----------
if (!file.exists(data_file)) {
  stop("Can't find ", data_file, " in ", getwd(),
       ". Check the file name and your working directory.")
}
d <- read.csv(data_file, stringsAsFactors = FALSE)

label_cols <- paste0("label_for_", items)
needed <- c("participant_id", "study_version", "image_display_order",
            "label_display_order", label_cols, "first_click_order",
            "n_changes", "total_time_s", "completed_before_on_device")
missing_cols <- setdiff(needed, names(d))
if (length(missing_cols) > 0) {
  stop("These columns are missing from the CSV: ", paste(missing_cols, collapse = ", "))
}

# Turns "a,b,c" into c("a", "b", "c")
split_list <- function(x) trimws(strsplit(x, ",", fixed = TRUE)[[1]])
is_complete_set <- function(x) length(x) == length(items) && setequal(x, items)

rows_in_file <- nrow(d)
d <- d[d$study_version %in% study_version, ]
d <- d[!d$participant_id %in% exclude_ids, ]
if (drop_repeats) d <- d[!tolower(d$completed_before_on_device) %in% "yes", ]
d <- d[!duplicated(d$participant_id), ]

valid <- vapply(seq_len(nrow(d)), function(i) {
  is_complete_set(unlist(d[i, label_cols])) &&
    is_complete_set(split_list(d$image_display_order[i])) &&
    is_complete_set(split_list(d$label_display_order[i])) &&
    !is.na(d$first_click_order[i]) && nzchar(d$first_click_order[i])
}, logical(1))
if (any(!valid)) {
  warning(sum(!valid), " incomplete or unreadable response(s) skipped: ",
          paste(d$participant_id[!valid], collapse = ", "))
}
d <- d[valid, ]
n <- nrow(d)
if (n < 2) stop("Need at least 2 usable responses; found ", n, ".")

dir.create(output_folder, showWarnings = FALSE)

# ---------- 2. Helpers ----------
heading <- function(x) cat("\n==== ", x, " ====\n", sep = "")
pct     <- function(x) paste0(round(100 * x), "%")
show_p  <- function(p) if (p < .001) "p < .001" else paste0("p = ", sprintf("%.3f", p))

# p-value: how often random simulations are at least as extreme as the real data
sim_p <- function(real, simulated) {
  (1 + sum(simulated >= real - 1e-9)) / (length(simulated) + 1)
}

save_graph <- function(plot, name, width = 7, height = 5) {
  ggsave(file.path(output_folder, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  if (interactive()) print(plot)
}
save_table <- function(table, name) {
  write.csv(table, file.path(output_folder, paste0(name, ".csv")), row.names = FALSE)
}

main_color <- "#0d7a69"
theme_set(theme_minimal(base_size = 13) +
            theme(panel.grid.minor = element_blank(), plot.title.position = "plot"))

# Row = participant, column = shape. Value = number of the word they chose.
answers <- sapply(label_cols, function(col) match(d[[col]], items))
dimnames(answers) <- list(NULL, items)

# Row = participant, column = item. Value = position on screen (1 to 4).
shape_pos <- t(sapply(d$image_display_order, function(x) match(items, split_list(x)), USE.NAMES = FALSE))
word_pos  <- t(sapply(d$label_display_order, function(x) match(items, split_list(x)), USE.NAMES = FALSE))
colnames(shape_pos) <- colnames(word_pos) <- items

expected <- answers == col(answers)     # TRUE where the word went to its own shape
d$n_expected <- rowSums(expected)

heading("DATA")
cat("Rows in file:", rows_in_file, "\nParticipants analyzed:", n, "\n")
if (n < 30) cat("NOTE: this is a small sample, so treat every result as preliminary.\n")

# Random answers: each simulated person matches the words to shapes at random
random_answers <- function() t(replicate(n, sample(4)))

# ---------- 3. Agreement ----------
heading("1. AGREEMENT")

counts <- sapply(1:4, function(s) tabulate(answers[, s], 4))
dimnames(counts) <- list(word = items, shape = items)
cat("How many people gave each word (rows) to each shape (columns):\n")
print(counts)

# Chance that two random participants chose the same word for a shape
pair_agreement <- function(a) {
  k <- sapply(1:4, function(s) tabulate(a[, s], 4))
  mean(colSums(k * (k - 1)) / (n * (n - 1)))
}
agreement <- pair_agreement(answers)
sims <- replicate(n_simulations, {
  a <- random_answers()
  c(pair_agreement(a), mean(rowSums(a == col(a))))
})
p_agreement <- sim_p(agreement, sims[1, ])
p_expected  <- sim_p(mean(d$n_expected), sims[2, ])

cat("\nAgreement between any two people: ", pct(agreement),
    " (guessing = 25%), ", show_p(p_agreement), "\n", sep = "")
cat("Average expected matches per person: ", round(mean(d$n_expected), 2),
    " of 4 (guessing = 1), ", show_p(p_expected), "\n", sep = "")
cat("People who made all 4 expected matches: ", sum(d$n_expected == 4), " of ", n,
    " (guessing = about 4%)\n", sep = "")

# Each expected pairing against 25% guessing
pairs <- do.call(rbind, lapply(1:4, function(i) {
  b <- binom.test(counts[i, i], n, p = 1 / 4)
  data.frame(pair = items[i], count = counts[i, i], n = n,
             proportion = counts[i, i] / n,
             ci_low = b$conf.int[1], ci_high = b$conf.int[2], p = b$p.value)
}))
pairs$p_adjusted <- p.adjust(pairs$p, "holm")   # corrected for doing 4 tests
cat("\nEach word with its expected shape, compared with 25% guessing:\n")
print(format(pairs, digits = 2), row.names = FALSE)
save_table(pairs, "expected_pairs")

heat <- as.data.frame(as.table(counts), responseName = "count")
heat$percent <- heat$count / n
heat$word <- factor(heat$word, levels = rev(items))
save_table(heat, "word_by_shape")
save_graph(
  ggplot(heat, aes(shape, word, fill = percent)) +
    geom_tile(color = "white", linewidth = 1.5) +
    geom_text(aes(label = pct(percent), color = percent > .55), size = 5) +
    scale_fill_gradient(low = "#eef5f3", high = main_color, limits = c(0, 1), guide = "none") +
    scale_color_manual(values = c("FALSE" = "#1c2230", "TRUE" = "white"), guide = "none") +
    coord_equal() + theme(panel.grid = element_blank()) +
    labs(title = "Which word went with which shape?",
         subtitle = paste0("Percent of people (n = ", n, "). Guessing would give 25% everywhere."),
         x = "Shape", y = "Word"),
  "1_agreement", 6, 6)

pairs$pair <- factor(pairs$pair, levels = items)
save_graph(
  ggplot(pairs, aes(pair, proportion)) +
    geom_col(fill = main_color, width = .6) +
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = .12) +
    geom_hline(yintercept = .25, linetype = "dashed") +
    scale_y_continuous(labels = pct, limits = c(0, 1)) +
    labs(title = "How often each word went to its expected shape",
         subtitle = "Dashed line = guessing (25%). Bars show 95% confidence intervals.",
         x = NULL, y = "Percent of people"),
  "1_expected_pairs")

# ---------- 4. Order effects ----------
heading("2. DID ON-SCREEN ORDER MATTER?")

# (a) Do people pair by position, such as the first word with the first shape?
word_pos_chosen <- sapply(1:4, function(s) word_pos[cbind(seq_len(n), answers[, s])])
position_match  <- function(wp, sp) mean(wp == sp)

# (b) and (c) Does the word chosen for a shape depend on where things appeared?
# Adds up chi-square statistics, one per item. Bigger = stronger link to position.
chi_sum <- function(position, choice) {
  sum(sapply(1:4, function(i) {
    observed <- matrix(tabulate(position[, i] + 4 * (choice[, i] - 1), 16), 4)
    e <- outer(rowSums(observed), colSums(observed)) / n
    sum(((observed - e)^2 / e)[e > 0])
  }))
}
shape_for_word <- t(apply(answers, 1, order))   # the shape each word was given to

real <- c(position_match(word_pos_chosen, shape_pos),
          chi_sum(shape_pos, answers),
          chi_sum(word_pos, shape_for_word))

# Keep everyone's answers, but shuffle which on-screen order they saw.
# If order doesn't matter, the real data should look like these shuffles.
sims <- replicate(n_simulations, {
  sp <- random_answers()
  wp <- random_answers()
  wpc <- sapply(1:4, function(s) wp[cbind(seq_len(n), answers[, s])])
  c(position_match(wpc, sp),
    chi_sum(shape_pos[sample(n), ], answers),
    chi_sum(word_pos[sample(n), ], shape_for_word))
})
order_tests <- data.frame(
  question = c("Words paired with shapes in the same position",
               "Shape's position affects the word it gets",
               "Word's position affects the shape it goes to"),
  p = sapply(1:3, function(i) sim_p(real[i], sims[i, ])))
order_tests$p_adjusted <- p.adjust(order_tests$p, "holm")
order_tests$result <- ifelse(order_tests$p_adjusted < .05,
                             "Possible order effect", "No order effect detected")
print(format(order_tests, digits = 2), row.names = FALSE)
cat("\nSame-position pairings: ", pct(real[1]), " (25% if order has no influence)\n", sep = "")
cat("NOTE: 'not detected' isn't proof of no influence, especially with few people.\n",
    "Check that the lines in 2_order_effects.png are also roughly flat.\n", sep = "")
save_table(order_tests, "order_tests")

by_position <- function(pos, correct, label) {
  do.call(rbind, lapply(1:4, function(k) {
    hit <- correct[pos == k]                    # one answer per person
    b <- binom.test(sum(hit), length(hit))
    data.frame(what = label, position = k, proportion = mean(hit),
               ci_low = b$conf.int[1], ci_high = b$conf.int[2])
  }))
}
# A word is correct when it went to its own shape, so `expected` works for both
order_plot <- rbind(by_position(shape_pos, expected, "Shape's position on screen"),
                    by_position(word_pos,  expected, "Word's position on screen"))
save_table(order_plot, "expected_by_position")
save_graph(
  ggplot(order_plot, aes(position, proportion)) +
    geom_hline(yintercept = .25, linetype = "dashed") +
    geom_line(color = main_color) +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), color = main_color) +
    facet_wrap(~what) +
    scale_y_continuous(labels = pct, limits = c(0, 1)) +
    labs(title = "Did on-screen order change the answers?",
         subtitle = "Flat lines = order didn't matter. Dashed line = guessing (25%).",
         x = "Position (1 = first)", y = "Expected matches"),
  "2_order_effects", 8, 5)

# ---------- 5. What people placed first ----------
heading("3. WHAT DO PEOPLE PLACE FIRST?")

# One row per placement. "kiki=bouba" means the word kiki went on the bouba shape.
moves <- do.call(rbind, lapply(seq_len(n), function(i) {
  parts <- do.call(rbind, strsplit(split_list(d$first_click_order[i]), "=", fixed = TRUE))
  data.frame(person = i, word = trimws(parts[, 1]), shape = trimws(parts[, 2]))
}))

# The order in which each person first used each word
first_use <- moves[!duplicated(moves[, c("person", "word")]), ]
first_use$step <- ave(first_use$person, first_use$person, FUN = seq_along)

first_word <- first_use$word[first_use$step == 1]
kb_first   <- sum(first_word %in% c("kiki", "bouba"))
kb_test    <- binom.test(kb_first, n, p = 1 / 2)
first_two  <- tapply(first_use$word[first_use$step <= 2], first_use$person[first_use$step <= 2],
                     function(w) setequal(w, c("kiki", "bouba")))
two_test   <- binom.test(sum(first_two), n, p = 1 / 6)

cat("Started with kiki or bouba: ", kb_first, " of ", n, " (", pct(kb_first / n),
    "; 50% if random), ", show_p(kb_test$p.value), "\n", sep = "")
cat("Placed both kiki and bouba before the others: ", sum(first_two), " of ", n, " (",
    pct(mean(first_two)), "; 17% if random), ", show_p(two_test$p.value), "\n", sep = "")

steps <- as.data.frame(table(word = factor(first_use$word, items), step = first_use$step),
                       responseName = "count")
steps$percent <- steps$count / n
save_table(steps, "placement_order")
cat("\nAverage step at which each word was first placed (2.5 if random):\n")
print(round(tapply(first_use$step, factor(first_use$word, items), mean), 2))

word_colors <- c(kiki = "#0d7a69", bouba = "#e08a1e", gloosh = "#4a6fb5", vrit = "#a34a78")
save_graph(
  ggplot(steps, aes(step, percent, fill = word)) +
    geom_col(position = "dodge", width = .75) +
    geom_hline(yintercept = .25, linetype = "dashed") +
    scale_fill_manual(values = word_colors) +
    scale_y_continuous(labels = pct) +
    labs(title = "Which words do people place first?",
         subtitle = "Dashed line = no preference (25%).",
         x = "Order placed (1 = first)", y = "Percent of people", fill = "Word"),
  "3_placement_order", 8, 5)

# ---------- 6. Changing answers ----------
heading("4. DO PEOPLE SWITCH ANSWERS?")

changed <- d$n_changes > 0
cat("Changed at least one answer: ", sum(changed), " of ", n, " (", pct(mean(changed)), ")\n", sep = "")

# Compare the first shape each word was put on with its final shape
first_use$final_shape <- items[shape_for_word[cbind(first_use$person, match(first_use$word, items))]]
first_use$switched <- first_use$shape != first_use$final_shape
switching <- do.call(rbind, lapply(items, function(w) {
  x <- first_use[first_use$word == w, ]
  data.frame(word = w, people_who_switched = sum(x$switched), percent = mean(x$switched),
             switched_to_expected   = sum(x$switched & x$final_shape == w),
             switched_from_expected = sum(x$switched & x$shape == w))
}))
cat("\nWords that ended up on a different shape from where they started:\n")
print(format(switching, digits = 2), row.names = FALSE)
save_table(switching, "switching")

if (any(changed) && any(!changed)) {
  cat("\nAverage expected matches: ", round(mean(d$n_expected[changed]), 2), " for people who changed, ",
      round(mean(d$n_expected[!changed]), 2), " for people who didn't\n", sep = "")
}

switching$word <- factor(switching$word, levels = items)
save_graph(
  ggplot(switching, aes(word, percent)) +
    geom_col(fill = main_color, width = .6) +
    geom_text(aes(label = pct(percent)), vjust = -.5) +
    scale_y_continuous(labels = pct, limits = c(0, 1)) +
    labs(title = "How often did people change their mind about each word?",
         subtitle = "Final shape was different from the first shape they tried. Lower suggests more certainty.",
         x = NULL, y = "Percent of people"),
  "4_switching", 8, 5)

# ---------- 7. Time ----------
heading("5. TIME")
cat("Typical (median) time: ", round(median(d$total_time_s, na.rm = TRUE), 1), " seconds\n", sep = "")
cat("Middle half of people: ",
    paste(round(quantile(d$total_time_s, c(.25, .75), na.rm = TRUE), 1), collapse = " to "),
    " seconds\n", sep = "")
save_graph(
  ggplot(d[!is.na(d$total_time_s) & d$total_time_s > 0, ], aes(total_time_s)) +
    geom_histogram(bins = 20, fill = main_color, color = "white") +
    scale_x_log10() +
    labs(title = "How long did people take?",
         subtitle = "Spacing is compressed on the right so very slow responses still fit.",
         x = "Seconds", y = "Number of people"),
  "5_time")

cat("\nDone. Graphs and tables are in: ", normalizePath(output_folder), "\n", sep = "")
