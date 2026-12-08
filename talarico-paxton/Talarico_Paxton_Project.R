# POLS 4130 | FINAL PROJECT | TALARICO VS. PAXTON: HOW THEY SOUNDED, WHAT THEY SAID,
#                            HOW THE CAMERA SHOWED THEM (2026 TEXAS U.S. SENATE RACE)
# Question: How did James Talarico (D) and Ken Paxton (R) differ in vocal delivery,
#           issue focus and camera framing, and did that change from the primaries
#           to the general election to election night?
# Data types: AUDIO (speech clips) + TEXT (Whisper transcripts, hand-checked)
#             + IMAGES (one still frame from the video per clip).
#
# Folder layout (open this folder as an RStudio project, like Week12_R.Rproj):
#   data/clips.csv                  one row per clip: who, which event, which file
#   data/audio/*.wav                the clips: mono, 16 kHz, 16-bit WAV (see README)
#   data/audio_trimmed/*.wav        created by P-2b: clips cut to the candidate only
#   data/frames/*.jpg               one still frame per clip, from the video
#   data/frame_checks.csv           created by P-6b; you check each face box by eye
#   data/transcripts_checked.csv    created by P-3; you correct it by listening
#   outputs/                        tables, poster figures and website files
#   models/                         Whisper model (downloaded once)
#
# clips.csv columns: clip_id, speaker (Talarico or Paxton), party (D or R),
#   phase (primary, general, election_night), context (speech, interview, ad),
#   source_type (campaign = the candidate's own channel or ad; news = TV or news outlet),
#   event_id, event_title, event_date, source_url, source_start, source_end,
#   audio_file, frame_time, frame_file. OPTIONAL: keep_from_sec, keep_to_sec, notes.
#
# With two candidates, this project compares SPEECHES, not groups of people: every
# result is "these clips from Talarico vs. these clips from Paxton".
#
# Run one block at a time with Ctrl/Cmd + Enter, as in class.
# Audio measurements reuse the Week 12 settings; image measurements reuse Week 11.
#
# One-time setup (uncomment if packages are missing):
# install.packages(c("tuneR", "soundgen", "dplyr", "tidyr", "ggplot2", "tidytext",
#                    "stringr", "htmltools", "base64enc", "magick", "image.libfacedetection"))
# install.packages("audio.whisper", repos = c("https://community.r-multiverse.org",
#                                           "https://cloud.r-project.org"))


# P-1 | PACKAGES AND FOLDERS ---------------------------------------------
library(tuneR)       # readWave(), extractWave(), writeWave()
library(soundgen)    # getRMS(), segment(), analyze()
library(dplyr)
library(tidyr)       # pivot_longer() / pivot_wider()
library(ggplot2)
library(tidytext)    # unnest_tokens()
library(stringr)     # str_to_lower(), str_count()
library(htmltools)
library(base64enc)
library(magick)                  # image_read(), image_scale(), image_draw()
library(image.libfacedetection)  # image_detect_faces()
dir.create("outputs", showWarnings = FALSE)
dir.create("models", showWarnings = FALSE)
dir.create("data/audio_trimmed", showWarnings = FALSE)

speaker_colors <- c(Paxton = "#b2182b", Talarico = "#2166ac")   # party colors
phase_levels <- c("primary", "general", "election_night")
phase_labels <- c(primary = "Primary", general = "General\nelection",
                  election_night = "Election\nnight")


# P-2 | LOAD THE CLIP LIST AND CHECK EVERY FILE ---------------------------
clips <- read.csv("data/clips.csv")
clips <- clips |> filter(audio_file != "")

needed_columns <- c("clip_id", "speaker", "party", "phase", "context", "source_type",
                    "event_id", "event_title", "event_date", "audio_file", "frame_file")
setdiff(needed_columns, names(clips))
# EXPECT: character(0). Any name printed here is a column clips.csv still needs.
count(clips, speaker, phase)
count(clips, speaker, context, source_type)
# EXPECT: speaker is only "Talarico" or "Paxton"; phase is primary, general or
# election_night; context is speech, interview or ad; source_type is campaign or news.
# Aim for the SAME mix of phases and contexts for both candidates (see README).

missing <- clips |> filter(!file.exists(audio_file) | !file.exists(frame_file))
missing |> select(clip_id, audio_file, frame_file)
# EXPECT: zero rows. Fix any path shown here before going on.

clips$duration_sec <- NA
clips$samp_rate <- NA
for (i in 1:nrow(clips)) {
  recording <- readWave(clips$audio_file[i])
  clips$duration_sec[i] <- length(recording@left) / recording@samp.rate
  clips$samp_rate[i] <- recording@samp.rate
}
clips |> select(clip_id, speaker, phase, context, duration_sec, samp_rate)
# Same formula as W12A-1: samples / samples per second = seconds.
# EXPECT: samp_rate 16000 for every clip, durations between about 30 and 90 s.


# P-2b | KEEP ONLY THE CANDIDATE'S VOICE IN THE AUDIO -----------------------
# Interviewers, crowd chants and ad narrators are not the candidate. Deleting their
# words from the TRANSCRIPT is not enough: duration, pauses and pitch come from the
# AUDIO. If someone else can be heard, write the candidate's start/end second here:
#   keep_from_sec = where the candidate starts (blank = 0)
#   keep_to_sec   = where the candidate stops  (blank = end of clip)
# Only clips with a value are cut; the originals in data/audio stay intact.
if (!"keep_from_sec" %in% names(clips)) clips$keep_from_sec <- NA
if (!"keep_to_sec" %in% names(clips)) clips$keep_to_sec <- NA
clips$trimmed <- FALSE
for (i in 1:nrow(clips)) {
  if (!is.na(clips$keep_from_sec[i]) | !is.na(clips$keep_to_sec[i])) {
    recording <- readWave(clips$audio_file[i])
    from_sec <- ifelse(is.na(clips$keep_from_sec[i]), 0, clips$keep_from_sec[i])
    to_sec <- ifelse(is.na(clips$keep_to_sec[i]), clips$duration_sec[i], clips$keep_to_sec[i])
    excerpt <- extractWave(recording, from = from_sec, to = to_sec, xunit = "time")
    new_file <- file.path("data/audio_trimmed", basename(clips$audio_file[i]))
    writeWave(excerpt, new_file, extensible = FALSE)
    clips$audio_file[i] <- new_file
    clips$duration_sec[i] <- length(excerpt@left) / excerpt@samp.rate
    clips$trimmed[i] <- TRUE
  }
}
clips |> filter(trimmed) |> select(clip_id, audio_file, duration_sec)
# Same tools as W12A-2. From here on, every measure (and Whisper) uses the trimmed file.

clips |> group_by(speaker) |>
  summarise(clips = n(), events = n_distinct(event_id),
            total_minutes = sum(duration_sec) / 60)
# Check the two candidates have similar numbers of clips, events and minutes.


# P-3 | TRANSCRIBE EVERY CLIP WITH WHISPER (SLOW: RUN ONCE) ----------------
# Raw machine output is saved, so you never need to rerun this block.
# NOTE: the saved outputs/transcripts_raw.csv for clips t06, t06b, p05 and p05b was made
# with Whisper small (faster-whisper), because audio.whisper's model download was not
# reachable where it was run. To redo it with base.en, delete that file and rerun.
# base.en is more accurate than the tiny.en model used in class; it is ~150 MB.
if (!file.exists("outputs/transcripts_raw.csv")) {
  library(audio.whisper)
  model <- whisper("base.en", model_dir = "models", use_gpu = FALSE)
  raw <- data.frame(clip_id = clips$clip_id, raw_transcript = NA)
  for (i in 1:nrow(clips)) {
    print(clips$clip_id[i])
    result <- predict(model, newdata = clips$audio_file[i], language = "en",
                      n_threads = 2, trace = FALSE)
    raw$raw_transcript[i] <- trimws(paste(result$data$text, collapse = " "))
  }
  write.csv(raw, "outputs/transcripts_raw.csv", row.names = FALSE)
}
raw <- read.csv("outputs/transcripts_raw.csv")

# Hand-check, as in W12B-4b. The first time, this writes a copy for you to correct.
if (!file.exists("data/transcripts_checked.csv")) {
  checked <- raw |> mutate(transcript = raw_transcript, checked_by_ear = "no")
  write.csv(checked, "data/transcripts_checked.csv", row.names = FALSE)
  message("Now open data/transcripts_checked.csv. Play each clip (P-10 player),",
          " fix the 'transcript' column, set checked_by_ear to yes, save, then continue.")
}
checked <- read.csv("data/transcripts_checked.csv")
count(checked, checked_by_ear)
# EXPECT before analysis: every clip "yes". Names matter here: Whisper often misspells
# "Talarico" and "Paxton", and P-4 counts them, so fix every spelling.

# HOW MANY WORDS DID YOU CORRECT? (for the poster's Limits)
raw_words <- raw |> unnest_tokens(word, raw_transcript) |> count(clip_id, word, name = "n_raw")
checked_words <- checked |> unnest_tokens(word, transcript) |> count(clip_id, word, name = "n_checked")
corrections <- full_join(raw_words, checked_words, by = c("clip_id", "word")) |>
  mutate(across(c(n_raw, n_checked), ~ coalesce(.x, 0L))) |>
  group_by(clip_id) |>
  summarise(whisper_words = sum(n_raw), words_corrected = sum(pmax(n_raw - n_checked, 0)))
corrections |> summarise(whisper_words = sum(whisper_words),
                         words_corrected = sum(words_corrected),
                         pct_corrected = 100 * words_corrected / whisper_words)
# words_corrected = Whisper words you removed or replaced.


# P-4 | TEXT FEATURES: ISSUES, THE OPPONENT, "WE" VS. "I", HEDGES -------------
# Short, transparent word lists, like issue_words in W12B-4b. Edit them after reading
# your transcripts, and report the final lists on the poster.
issue_dictionary <- data.frame(
  word = c("border", "immigration", "immigrants", "illegal", "cartels", "deportation", "migrants",
           "economy", "jobs", "prices", "inflation", "costs", "groceries", "wages", "taxes", "housing", "rent",
           "corruption", "corrupt", "scandal", "scandals", "impeached", "impeachment", "accountable", "accountability", "billionaires", "donors",
           "god", "faith", "jesus", "church", "christian", "scripture", "pray", "prayer",
           "health", "healthcare", "medicaid", "medicare", "insurance", "hospitals", "abortion",
           "school", "schools", "teachers", "teacher", "education", "students", "vouchers",
           "oil", "gas", "energy", "drilling", "pipeline", "pipelines",
           "socialist", "socialists", "socialism", "communist", "marxist", "radical", "radicals", "woke"),
  issue = c(rep("immigration_border", 7), rep("economy_costs", 10),
            rep("corruption_accountability", 10), rep("faith", 8),
            rep("health", 7), rep("education", 7),
            rep("energy", 6), rep("socialism_radical", 8)))
# energy and socialism_radical were added after reading the transcripts (Paxton's clips
# talk about oil and gas and call Talarico a socialist), as the comment above says to.

# Phrases are counted on the full lower-case text with str_count().
hedge_pattern <- "\\b(maybe|perhaps|possibly|probably|seems|i guess|i suppose|somewhat|sort of|kind of)\\b"
not_hedge_pattern <- "\\b(what|which|this|that|these|those|any|some|every|the|a|one|same|other) (kind|sort) of\\b"
# The opponent: each candidate's mentions of the OTHER candidate by name.
name_pattern <- c(Talarico = "\\b(james )?talarico('s)?\\b", Paxton = "\\b(ken )?paxton('s)?\\b")

text_features <- checked |>
  left_join(clips |> select(clip_id, speaker), by = "clip_id") |>
  mutate(text = str_to_lower(transcript),
         opponent = ifelse(speaker == "Talarico", "Paxton", "Talarico"),
         opponent_mentions = str_count(text, name_pattern[opponent]) +
                             str_count(text, "\\bmy opponent\\b"),
         hedges = pmax(str_count(text, hedge_pattern) - str_count(text, not_hedge_pattern), 0),
         we_words = str_count(text, "\\b(we|us|our|ours|we're|we've|we'll)\\b"),
         i_words = str_count(text, "\\b(i|me|my|mine|i'm|i've|i'll)\\b")) |>
  select(clip_id, opponent_mentions, hedges, we_words, i_words)

tokens <- checked |> select(clip_id, transcript) |> unnest_tokens(word, transcript)
word_counts <- tokens |> count(clip_id, name = "word_count")
issue_counts <- tokens |>
  inner_join(issue_dictionary, by = "word") |>
  count(clip_id, issue) |>
  pivot_wider(names_from = issue, values_from = n, values_fill = 0, names_prefix = "words_")
text_features <- word_counts |>
  left_join(text_features, by = "clip_id") |>
  left_join(issue_counts, by = "clip_id")
for (column in paste0("words_", unique(issue_dictionary$issue))) {
  if (!column %in% names(text_features)) text_features[[column]] <- 0L
}
# The loop adds a 0 column for any issue whose words never appear in any clip.
text_features <- text_features |>
  mutate(across(starts_with("words_"), ~ coalesce(.x, 0L)),
         opponent_per_100 = 100 * opponent_mentions / word_count,
         hedges_per_100 = 100 * hedges / word_count,
         we_share = ifelse(we_words + i_words > 0, we_words / (we_words + i_words), NA))
text_features
# we_share: of all first-person words, the share that are "we/us/our" (1 = all "we").
# Read a few matches of each list before trusting it: "god" in "oh my god" is not faith.


# P-5 | TIMING: PAUSES (SAME SETTINGS AS W12A-6) ----------------------------
timing <- data.frame()
for (i in 1:nrow(clips)) {
  clip_file <- clips$audio_file[i]
  print(clips$clip_id[i])
  rms_result <- getRMS(clip_file, windowLength = 50, step = 50, normalize = FALSE)
  segments <- segment(clip_file, input = "env", shortestPause = 300,
                      shortestSyl = 100, propNoise = 0.1, SNR = 6,
                      reverb_pars = NULL, plot = FALSE)
  pauses <- segments$syllables |> filter(syllable > 1, pauseLen >= 300)
  one_clip <- data.frame(clip_id = clips$clip_id[i],
                         rms_mean = mean(rms_result$detailed) / 32768,
                         n_pauses = nrow(pauses),
                         pause_pct = 100 * sum(pauses$pauseLen) / 1000 / clips$duration_sec[i],
                         mean_pause_sec = mean(pauses$pauseLen) / 1000)
  timing <- bind_rows(timing, one_clip)
}
timing
# rms_mean is a CHECK only: it depends on each venue's microphone and the video's
# audio level. Rallies also have crowd noise, which shortens detected pauses:
# compare pauses within a context (speech vs. speech), and say so on the poster.
# mean_pause_sec is NaN when a clip has no pause >= 0.3 s: listen to that clip.


# P-6 | PITCH: PITCH VARIATION AND PITCH RELATIVE TO EACH CANDIDATE'S OWN VOICE --
# 70-400 Hz covers typical adult speaking voices (the W12 class range was 70-350).
pitch_frames <- data.frame()
for (i in 1:nrow(clips)) {
  print(clips$clip_id[i])
  acoustics <- analyze(clips$audio_file[i], pitchFloor = 70, pitchCeiling = 400,
                       priorMean = NA, pitchMethods = "autocor",
                       nFormants = 0, loudness = NULL, roughness = NULL,
                       novelty = NULL, plot = FALSE)
  voice <- acoustics$detailed |>
    transmute(clip_id = clips$clip_id[i], speaker = clips$speaker[i], pitch_hz = pitch) |>
    filter(!is.na(pitch_hz))
  pitch_frames <- bind_rows(pitch_frames, voice)
}
# Semitones (st) RELATIVE to each candidate's own median put both voices on the same
# scale: +2 st = two piano keys above his usual pitch. Raw Hz would mostly compare
# two different throats.
speaker_baseline <- pitch_frames |> group_by(speaker) |>
  summarise(speaker_median_hz = median(pitch_hz))
pitch_frames <- pitch_frames |>
  left_join(speaker_baseline, by = "speaker") |>
  mutate(st = 12 * log2(pitch_hz / speaker_median_hz))

# OCTAVE ERRORS: the tracker sometimes jumps to half or double the true pitch (about
# 12 st away), which inflates an SD. Frames more than an octave away are dropped.
octave_check <- pitch_frames |>
  summarise(frames = n(), dropped = sum(abs(st) > 12), pct_dropped = 100 * dropped / frames)
octave_check
pitch_frames <- pitch_frames |> filter(abs(st) <= 12)

voice_results <- pitch_frames |>
  group_by(clip_id) |>
  summarise(pitch_median_hz = median(pitch_hz),
            pitch_rel_st = median(st),          # this clip vs. the candidate's usual pitch
            pitch_spread_st = sd(st),           # how much pitch moves: expressiveness
            pitch_iqr_st = IQR(st),             # robustness check for pitch_spread_st
            voiced_frames = n())
voice_results
# pitch_rel_st compares one candidate's clips with each other (e.g. rally vs. interview).
# pitch_spread_st is comparable ACROSS the two candidates because it is in semitones.


# P-6b | IMAGES: FACE SIZE, POSITION AND BRIGHTNESS IN EACH FRAME (WEEK 11) ---
# One still frame per clip, taken at the middle of the clip (frame_time).
# Same steps as W11A-6 and W11B-6: 640-pixel copy, face boxes, largest box, gray mean.
image_results <- data.frame()
for (i in 1:nrow(clips)) {
  picture <- image_scale(image_read(clips$frame_file[i]), "640x640>")
  faces <- image_detect_faces(picture)
  image_size <- image_info(picture)
  boxes <- mutate(faces$detections, area = width * height,
                  face_pct = 100 * area / (image_size$width * image_size$height),
                  center_x = (x + width / 2) / image_size$width)
  largest <- slice_max(boxes, area, n = 1, with_ties = FALSE)
  gray_pixels <- image_data(image_convert(picture, colorspace = "gray"), channels = "gray")
  one_frame <- data.frame(clip_id = clips$clip_id[i],
                          detected_faces = faces$nr,
                          largest_face_pct = first(largest$face_pct),
                          largest_x = first(largest$center_x),
                          largest_share = first(largest$area) / sum(boxes$area),
                          brightness = mean(as.integer(gray_pixels)) / 255)
  image_results <- bind_rows(image_results, one_frame)
}
image_results <- mutate(image_results,
  position = cut(largest_x, breaks = c(0, 1/3, 2/3, 1), labels = c("left", "center", "right")))
image_results
# NA face size = no face detected (W11A-6). detected_faces also shows crowd shots:
# many boxes = the candidate shown among supporters.

# CHECK BY EYE, as in W11B-5: the largest box is the face NEAREST the camera, which may
# be an interviewer, a supporter behind the podium, or a false positive (the W11 "sleeve").
if (!file.exists("data/frame_checks.csv")) {
  write.csv(data.frame(clip_id = clips$clip_id, largest_is_speaker = ""),
            "data/frame_checks.csv", row.names = FALSE)
  message("Open data/frame_checks.csv. For each clip, run the viewer below and write",
          " yes or no in largest_is_speaker: is the red box the candidate's face?")
}
view_id <- clips$clip_id[1]   # change to each clip_id in turn
picture <- image_scale(image_read(clips$frame_file[clips$clip_id == view_id]), "640x640>")
largest <- image_detect_faces(picture)$detections |> mutate(area = width * height) |>
  slice_max(area, n = 1, with_ties = FALSE)
marked_picture <- image_draw(picture)
with(largest, rect(x, y, x + width, y + height, border = "red", lwd = 4))
dev.off()
plot(marked_picture)
title(main = paste(view_id, "| is the red box the candidate?"))
# No red box = no face detected: write no.

frame_checks <- read.csv("data/frame_checks.csv")
count(frame_checks, largest_is_speaker)
# EXPECT before analysis: every clip yes or no. Face size is analyzed ONLY for "yes".
image_results <- image_results |>
  left_join(frame_checks, by = "clip_id") |>
  mutate(speaker_face_pct = ifelse(largest_is_speaker %in% "yes", largest_face_pct, NA))


# P-7 | ONE ROW PER CLIP: THE RESEARCH TABLE ------------------------------
research <- clips |>
  left_join(text_features, by = "clip_id") |>
  left_join(timing, by = "clip_id") |>
  left_join(voice_results, by = "clip_id") |>
  left_join(image_results, by = "clip_id") |>
  left_join(checked |> select(clip_id, transcript), by = "clip_id") |>
  mutate(words_per_min = word_count / (duration_sec / 60),
         speaker = factor(speaker, levels = c("Paxton", "Talarico")),
         phase = factor(phase, levels = phase_levels),
         context = factor(context, levels = c("speech", "interview", "ad")))
research |> select(clip_id, speaker, phase, context, words_per_min, pause_pct,
                   pitch_spread_st, opponent_per_100, hedges_per_100, speaker_face_pct)
write.csv(research, "outputs/research_data.csv", row.names = FALSE)
# EXPECT: one row per clip, no NA in speaker, phase or context (check the spelling in
# clips.csv if there is). The reference levels are Paxton, primary and speech.


# P-8 | COMPARE THE TWO CANDIDATES ----------------------------------------
speaker_summary <- research |>
  group_by(speaker) |>
  summarise(clips = n(), events = n_distinct(event_id),
            mean_wpm = mean(words_per_min), mean_pause_pct = mean(pause_pct),
            mean_pause_sec = mean(mean_pause_sec, na.rm = TRUE),
            mean_pitch_spread_st = mean(pitch_spread_st),
            mean_pitch_iqr_st = mean(pitch_iqr_st),
            mean_opponent_per_100 = mean(opponent_per_100),
            mean_hedges_per_100 = mean(hedges_per_100),
            mean_we_share = mean(we_share, na.rm = TRUE),
            frames_checked = sum(largest_is_speaker %in% "yes"),
            mean_face_pct = mean(speaker_face_pct, na.rm = TRUE))
speaker_summary
context_summary <- research |>
  group_by(speaker, context) |>
  summarise(clips = n(), mean_wpm = mean(words_per_min), mean_pause_pct = mean(pause_pct),
            mean_pitch_spread_st = mean(pitch_spread_st),
            mean_pitch_rel_st = mean(pitch_rel_st), .groups = "drop")
context_summary
# Each candidate in each speaking context: does a rally speech sound different from an
# interview? pitch_rel_st > 0 = higher than his own usual pitch in that context.

# POSTER FIGURE 1: one dot per clip, four delivery measures, shape = context.
fig1_data <- research |>
  pivot_longer(c(words_per_min, pause_pct, mean_pause_sec, pitch_spread_st),
               names_to = "measure", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(measure = recode(measure,
    words_per_min = "Speech rate (words/min)", pause_pct = "Pause time (% of clip)",
    mean_pause_sec = "Mean pause (s)", pitch_spread_st = "Pitch variation (semitones)"))
fig1_means <- fig1_data |> group_by(speaker, measure) |> summarise(value = mean(value), .groups = "drop")
fig1 <- ggplot(fig1_data, aes(speaker, value, fill = speaker)) +
  geom_col(data = fig1_means, width = 0.6, alpha = 0.85) +
  geom_point(aes(shape = context), position = position_jitter(width = 0.12, seed = 4130),
             size = 2.4, color = "grey15") +
  facet_wrap(~ measure, scales = "free_y") +
  scale_fill_manual(values = speaker_colors, guide = "none") +
  labs(x = NULL, y = NULL, shape = "Context") +   # bar = mean; dots = clips
  theme_minimal(base_size = 20)
fig1
ggsave("outputs/fig1_delivery_by_candidate.png", fig1, width = 9, height = 5.2, dpi = 300)


# P-9 | WHAT DID EACH CANDIDATE TALK ABOUT? -------------------------------
issue_columns <- paste0("words_", unique(issue_dictionary$issue))
issue_summary <- research |>
  select(clip_id, speaker, word_count, all_of(issue_columns)) |>
  pivot_longer(all_of(issue_columns), names_to = "issue", values_to = "n",
               names_prefix = "words_") |>
  group_by(speaker, issue) |>
  summarise(per_100 = 100 * sum(n) / sum(word_count), .groups = "drop")
issue_summary
# Issue words per 100 words, pooled over each candidate's clips. (issue_columns names
# the six dictionary columns, so words_per_min is not mistaken for an issue.)

issue_labels <- c(immigration_border = "Immigration & border", economy_costs = "Economy & costs",
                  corruption_accountability = "Corruption & accountability", faith = "Faith",
                  health = "Health", education = "Education", energy = "Energy",
                  socialism_radical = "Socialism & \"radical\"")
issue_summary <- issue_summary |> mutate(issue_label = recode(issue, !!!issue_labels))
# POSTER FIGURE 2: issue words per 100 words, by candidate.
fig2 <- ggplot(issue_summary, aes(reorder(issue_label, per_100), per_100, fill = speaker)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  coord_flip() +
  scale_fill_manual(values = speaker_colors) +
  labs(x = NULL, y = "Issue words per 100 words", fill = NULL) +
  theme_minimal(base_size = 20) + theme(legend.position = "top")
fig2
ggsave("outputs/fig2_issues_by_candidate.png", fig2, width = 9, height = 3.8, dpi = 300)


# P-9b | DID IT CHANGE OVER THE CAMPAIGN? -----------------------------------
phase_summary <- research |>
  group_by(speaker, phase) |>
  summarise(clips = n(), events = n_distinct(event_id),
            opponent_per_100 = mean(opponent_per_100),
            words_per_min = mean(words_per_min),
            pitch_spread_st = mean(pitch_spread_st),
            we_share = mean(we_share, na.rm = TRUE), .groups = "drop")
phase_summary
# Report clips and events for every cell: a phase with one event is one occasion.

# POSTER FIGURE 3: mentions of the opponent and speech rate, by campaign phase.
fig3_data <- phase_summary |>
  pivot_longer(c(opponent_per_100, words_per_min), names_to = "measure", values_to = "value") |>
  mutate(measure = recode(measure, opponent_per_100 = "Opponent mentions / 100 words",
                          words_per_min = "Speech rate (words/min)"))
fig3 <- ggplot(fig3_data, aes(phase, value, fill = speaker)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  facet_wrap(~ measure, scales = "free_y", ncol = 2) +
  scale_fill_manual(values = speaker_colors) +
  scale_x_discrete(labels = phase_labels) +
  labs(x = NULL, y = NULL, fill = NULL) +
  theme_minimal(base_size = 20) + theme(legend.position = "top")
fig3
ggsave("outputs/fig3_change_over_campaign.png", fig3, width = 9, height = 3.9, dpi = 300)


# P-9c | CAMERA FRAMING: OWN ADS AND CHANNELS VS. NEWS COVERAGE -----------------
framing_summary <- research |>
  filter(largest_is_speaker %in% "yes") |>
  group_by(speaker, source_type) |>
  summarise(frames = n(), mean_face_pct = mean(largest_face_pct),
            share_centered = mean(position == "center"),
            mean_faces = mean(detected_faces), .groups = "drop")
framing_summary
# Q4 needs the campaigns' own videos; so far every clip frame is news coverage, so the
# camera figure (Figure 4) uses the larger frame sample in P-9d below.


# P-9d | PICTURES: ONE FRAME PER SECOND OF VIDEO (THE FRAME SAMPLE) --------------
# A larger image sample from the same footage: one still per second of the screen
# recording, saved in data/frame_sample/. Same steps as W11A-6 and P-6b.
# data/frame_sample.csv was labeled BY EYE, frame by frame:
#   speech      = whose speech the frame comes from (Talarico or Paxton)
#   on_screen   = who the camera shows: Talarico, Paxton, crowd, or other (not the video)
#   shot        = wide or close (Talarico's rally was filmed in both)
#   player_controls = yes if the phone's play/skip buttons cover the picture
#   largest_is_candidate = yes if the red (largest) box is the candidate's face
frame_sample <- read.csv("data/frame_sample.csv")
frame_sample[c("detected_faces", "largest_face_pct", "largest_x", "brightness")] <- NA
for (i in 1:nrow(frame_sample)) {
  picture <- image_scale(image_read(frame_sample$frame_file[i]), "640x640>")
  faces <- image_detect_faces(picture)
  image_size <- image_info(picture)
  boxes <- mutate(faces$detections, area = width * height,
                  face_pct = 100 * area / (image_size$width * image_size$height),
                  center_x = (x + width / 2) / image_size$width)
  largest <- slice_max(boxes, area, n = 1, with_ties = FALSE)
  gray_pixels <- image_data(image_convert(picture, colorspace = "gray"), channels = "gray")
  frame_sample$detected_faces[i] <- faces$nr
  frame_sample$largest_face_pct[i] <- first(largest$face_pct)
  frame_sample$largest_x[i] <- first(largest$center_x)
  frame_sample$brightness[i] <- mean(as.integer(gray_pixels)) / 255
}
frame_sample <- frame_sample |>
  mutate(position = cut(largest_x, breaks = c(0, 1/3, 2/3, 1), labels = c("left", "center", "right")),
         usable = player_controls == "no" & on_screen != "other",
         candidate_face = usable & largest_is_candidate == "yes" & on_screen == speech,
         speech = factor(speech, levels = c("Paxton", "Talarico")))
count(frame_sample, speech, on_screen, usable)
# EXPECT: 116 frames; frames with the player buttons showing are kept but not measured.

# Where did the camera point during each speech? (usable frames only)
camera_summary <- frame_sample |>
  filter(usable) |>
  group_by(speech) |>
  summarise(frames = n(), share_candidate = mean(on_screen == speech),
            share_crowd = mean(on_screen == "crowd"),
            share_wide = mean(shot == "wide"),
            candidate_frames = sum(candidate_face),
            mean_face_pct = mean(largest_face_pct[candidate_face]),
            share_centered = mean(position[candidate_face] == "center"),
            .groups = "drop")
camera_summary
frame_model <- lm(largest_face_pct ~ speech, data = filter(frame_sample, candidate_face))
frame_ci <- data.frame(outcome = "frame_face_pct", term = names(coef(frame_model)),
                       estimate = coef(frame_model), conf.low = confint(frame_model)[, 1],
                       conf.high = confint(frame_model)[, 2], n = nobs(frame_model))
frame_ci
# speechTalarico = Talarico's mean face size minus Paxton's, per frame. Frames one second
# apart are NOT independent (it is the same shot), so the interval is far too narrow:
# describe it, don't test it.

# POSTER FIGURE 4 (scatter): one dot per frame where the largest face is the candidate,
# x = seconds into that candidate's part of the recording, y = face size.
fig4_data <- frame_sample |>
  filter(candidate_face) |>
  group_by(speech) |>
  mutate(seconds_in = recording_sec - min(recording_sec)) |>
  ungroup()
fig4 <- ggplot(fig4_data, aes(seconds_in, largest_face_pct, color = speech, shape = shot)) +
  geom_point(size = 3, alpha = 0.85) +
  scale_color_manual(values = speaker_colors) +
  labs(x = "Seconds into the speech (one dot per second of video)",
       y = "Face (% of frame)", color = NULL, shape = "Shot") +
  theme_minimal(base_size = 20)
fig4
ggsave("outputs/fig4_framing.png", fig4, width = 9, height = 3.1, dpi = 300)


# P-10 | LISTEN: CONNECT THE NUMBERS TO THE VOICES --------------------------
# One typical clip per candidate: the clip closest to his own median speech rate.
typical <- research |>
  group_by(speaker) |>
  slice_min(abs(words_per_min - median(words_per_min)), n = 1, with_ties = FALSE) |>
  ungroup()
talarico_clip <- filter(typical, speaker == "Talarico")
paxton_clip <- filter(typical, speaker == "Paxton")
html_print(tagList(
  tags$h3(paste0("Talarico, ", talarico_clip$event_title, " (", round(talarico_clip$words_per_min), " words/min)")),
  tags$p(talarico_clip$transcript),
  tags$audio(controls = NA, src = dataURI(file = talarico_clip$audio_file, mime = "audio/wav")),
  tags$h3(paste0("Paxton, ", paxton_clip$event_title, " (", round(paxton_clip$words_per_min), " words/min)")),
  tags$p(paxton_clip$transcript),
  tags$audio(controls = NA, src = dataURI(file = paxton_clip$audio_file, mime = "audio/wav"))
))
# To hear any clip while checking transcripts or choosing keep_from/keep_to seconds:
# html_print(tags$audio(controls = NA, src = dataURI(file = "data/audio/t01.wav", mime = "audio/wav")))


# P-11 | REGRESSION: CANDIDATE DIFFERENCE, HOLDING CONTEXT CONSTANT -----------
# Clip level, as in W11B-9: lm() expresses a mean difference. speakerTalarico =
# Talarico's mean minus Paxton's, comparing clips from the same context (speech,
# interview or ad). One model per outcome; the loop collects the results.
outcomes <- c("words_per_min", "pause_pct", "mean_pause_sec", "pitch_spread_st",
              "opponent_per_100", "hedges_per_100", "we_share", "speaker_face_pct")
predictors <- if (n_distinct(research$context) > 1) "speaker + context" else "speaker"
model_table <- data.frame()
for (outcome in outcomes) {
  usable <- research[!is.na(research[[outcome]]), ]
  if (nrow(usable) < 4 || n_distinct(usable$speaker) < 2) next   # too few clips to compare
  model <- lm(as.formula(paste(outcome, "~", predictors)), data = research)
  one_model <- data.frame(outcome = outcome, term = names(coef(model)),
                          estimate = coef(model), conf.low = confint(model)[, 1],
                          conf.high = confint(model)[, 2], n = nobs(model))
  model_table <- bind_rows(model_table, one_model)
}
rownames(model_table) <- NULL
model_table |> filter(term == "speakerTalarico")
# lm() drops clips with NA (no checked frame, no detected pause), so n varies.
# Clips from the same event are not independent, so these intervals are too narrow:
# treat them as a rough guide. This describes these clips of two people, not
# Democrats vs. Republicans, and it does not explain why Talarico won.


# P-12 | SAVE EVERYTHING FOR THE POSTER AND WEBSITE ---------------------------
write.csv(speaker_summary, "outputs/speaker_summary.csv", row.names = FALSE)
write.csv(context_summary, "outputs/context_summary.csv", row.names = FALSE)
write.csv(issue_summary, "outputs/issue_summary.csv", row.names = FALSE)
write.csv(phase_summary, "outputs/phase_summary.csv", row.names = FALSE)
write.csv(framing_summary, "outputs/framing_summary.csv", row.names = FALSE)
write.csv(frame_sample, "outputs/frame_sample_data.csv", row.names = FALSE)
write.csv(camera_summary, "outputs/camera_summary.csv", row.names = FALSE)
write.csv(frame_ci, "outputs/frame_model.csv", row.names = FALSE)
write.csv(model_table, "outputs/model_table.csv", row.names = FALSE)
write.csv(corrections, "outputs/transcript_corrections.csv", row.names = FALSE)
write.csv(octave_check, "outputs/pitch_octave_check.csv", row.names = FALSE)
# Example frame for the poster: the checked frame with the tightest close-up, box drawn.
if (any(research$largest_is_speaker %in% "yes")) {
example <- research |> filter(largest_is_speaker %in% "yes") |>
  slice_max(largest_face_pct, n = 1, with_ties = FALSE)
picture <- image_scale(image_read(example$frame_file), "640x640>")
largest <- image_detect_faces(picture)$detections |> mutate(area = width * height) |>
  slice_max(area, n = 1, with_ties = FALSE)
marked_picture <- image_draw(picture)
abline(v = c(1/3, 2/3) * image_info(picture)$width, col = "white", lty = 2, lwd = 3)
with(largest, rect(x, y, x + width, y + height, border = "red", lwd = 4))
dev.off()
image_write(marked_picture, "outputs/example_frame.jpg")
writeLines(paste0(example$speaker, ", ", example$event_title, " (", example$event_date,
                  "). Face box = ", round(example$largest_face_pct, 1), "% of frame."),
           "outputs/example_frame_caption.txt")
}

# For the website: the two typical clips from P-10, with a label each.
file.copy(talarico_clip$audio_file, "outputs/listen_talarico.wav", overwrite = TRUE)
file.copy(paxton_clip$audio_file, "outputs/listen_paxton.wav", overwrite = TRUE)
writeLines(paste0(talarico_clip$event_title, " (", talarico_clip$event_date, "): ",
                  round(talarico_clip$words_per_min), " words per minute"), "outputs/listen_talarico.txt")
writeLines(paste0(paxton_clip$event_title, " (", paxton_clip$event_date, "): ",
                  round(paxton_clip$words_per_min), " words per minute"), "outputs/listen_paxton.txt")
# To update the website: render poster.qmd, then copy poster.html into the website's
# talarico-paxton/ folder and everything in outputs/ into talarico-paxton/outputs/.
# Render the website and push: the figures and audio players appear on Research.
# Poster checklist: question, how clips were chosen (table of events), Figures 1-4,
# model_table rows for speakerTalarico, two clips to hear, word lists, limits:
# - transcription errors: words_corrected from transcript_corrections.csv
# - crowd noise and music shorten detected pauses; clips trimmed to the candidate (P-2b)
# - pitch tracking can jump an octave: pct_dropped from pitch_octave_check.csv
# - two candidates and a hand-picked set of events: describes these clips, not parties
# - clips from one event are not independent; ads are scripted and edited
# - face detector misses and false positives; one frame per clip; framing reflects
#   whoever chose the shot (campaign or news outlet)
