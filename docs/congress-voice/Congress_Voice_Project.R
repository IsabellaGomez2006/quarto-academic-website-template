# POLS 4130 | FINAL PROJECT | GENDER AND VOCAL DELIVERY IN CONGRESSIONAL HEARINGS
# Question: Do male and female members of Congress speak differently when they
#           question witnesses, and does delivery change with the issue discussed?
#           Do hearing cameras frame women and men the same way?
# Data types: AUDIO (hearing clips) + TEXT (Whisper transcripts, hand-checked)
#             + IMAGES (one still frame from the hearing video per clip).
#
# Folder layout (open this folder as an RStudio project, like Week12_R.Rproj):
#   data/clips.csv                  one row per clip: who, what hearing, which file
#   data/audio/*.wav                the clips: mono, 16 kHz, 16-bit WAV (see README)
#   data/audio_trimmed/*.wav        created by P-2b: clips cut to the legislator only
#   data/frames/*.jpg               one still frame per clip, from the hearing video
#   data/frame_checks.csv           created by P-6b; you check each face box by eye
#   data/transcripts_checked.csv    created by P-3; you correct it by listening
#   outputs/                        tables and poster figures are saved here
#   models/                         Whisper model (downloaded once)
#
# clips.csv columns: clip_id, speaker, gender (man/woman), party (D/R/I), issue_area
#   (economy, health, security, education_family), hearing_title, hearing_date,
#   audio_file, frame_file. OPTIONAL: keep_from_sec, keep_to_sec (see P-2b).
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


# P-2 | LOAD THE CLIP LIST AND CHECK EVERY FILE ---------------------------
clips <- read.csv("data/clips.csv")
clips <- clips |> filter(audio_file != "")

needed_columns <- c("clip_id", "speaker", "gender", "party", "issue_area",
                    "hearing_title", "hearing_date", "audio_file", "frame_file")
setdiff(needed_columns, names(clips))
# EXPECT: character(0). Any name printed here is a column clips.csv still needs.
count(clips, gender)
count(clips, issue_area)
# EXPECT: gender is only "man" or "woman" (any other spelling becomes NA in P-7).
# issue_area is only economy, health, security, education_family (Figure 2 labels).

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
clips |> select(clip_id, speaker, gender, duration_sec, samp_rate)
# Same formula as W12A-1: samples / samples per second = seconds.
# EXPECT: samp_rate 16000 for every clip, durations between about 45 and 90 s.


# P-2b | KEEP ONLY THE LEGISLATOR'S VOICE IN THE AUDIO ----------------------
# Deleting a witness's words from the TRANSCRIPT is not enough: duration, pauses
# and pitch are measured on the AUDIO. If a witness (or the chair) can be heard,
# listen to the clip and write the legislator's start/end second in clips.csv:
#   keep_from_sec = where the legislator starts (blank = 0)
#   keep_to_sec   = where the legislator stops  (blank = end of clip)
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
# Same tools as W12A-2: extractWave() keeps the chosen seconds; writeWave() saves them.
# From here on, every measure (and Whisper) uses the trimmed file.
# If you trim AFTER P-3 has already run, the raw transcript still covers the full clip:
# delete the cut words from transcripts_checked.csv so text and audio match.

clips |> group_by(gender) |>
  summarise(speakers = n_distinct(speaker), clips = n(),
            total_minutes = sum(duration_sec) / 60)
# Check the design is balanced before measuring anything.


# P-3 | TRANSCRIBE EVERY CLIP WITH WHISPER (SLOW: RUN ONCE) ----------------
# Raw machine output is saved, so you never need to rerun this block.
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
# EXPECT before analysis: every clip "yes".

# HOW MANY WORDS DID YOU CORRECT? (the [N] on the poster's Limits)
raw_words <- raw |> unnest_tokens(word, raw_transcript) |> count(clip_id, word, name = "n_raw")
checked_words <- checked |> unnest_tokens(word, transcript) |> count(clip_id, word, name = "n_checked")
corrections <- full_join(raw_words, checked_words, by = c("clip_id", "word")) |>
  mutate(across(c(n_raw, n_checked), ~ coalesce(.x, 0L))) |>
  group_by(clip_id) |>
  summarise(whisper_words = sum(n_raw), words_corrected = sum(pmax(n_raw - n_checked, 0)))
corrections |> summarise(whisper_words = sum(whisper_words),
                         words_corrected = sum(words_corrected),
                         pct_corrected = 100 * words_corrected / whisper_words)
# words_corrected = Whisper words you removed or replaced. If you deleted witness words
# from a transcript (instead of trimming the audio in P-2b), they are counted here too.


# P-4 | TEXT FEATURES: WORDS, ISSUE WORDS, HEDGES ---------------------------
issue_dictionary <- data.frame(
  word = c("economy", "economic", "jobs", "inflation", "tax", "taxes", "wages", "prices",
           "health", "healthcare", "medicare", "medicaid", "insurance", "hospital", "hospitals", "drug", "drugs",
           "defense", "military", "security", "war", "troops", "border", "terrorism",
           "school", "schools", "education", "students", "children", "child", "childcare", "families"),
  issue = c(rep("economy", 8), rep("health", 9), rep("security", 7), rep("education_family", 8)))

# Hedges are counted as PHRASES on the full text, so "kind of" / "sort of" count
# but "what kind of ..." (a question, very common in hearings) does not.
hedge_pattern <- "\\b(maybe|perhaps|possibly|probably|seems|i guess|i suppose|somewhat|sort of|kind of)\\b"
not_hedge_pattern <- "\\b(what|which|this|that|these|those|any|some|every|the|a|one|same|other) (kind|sort) of\\b"
# Short, transparent lists, like issue_words in W12B-4b. Edit them for your hearings,
# and report the final lists on the poster.

hedge_counts <- checked |>
  mutate(text = str_to_lower(transcript),
         hedges = pmax(str_count(text, hedge_pattern) - str_count(text, not_hedge_pattern), 0)) |>
  select(clip_id, hedges)

tokens <- checked |> select(clip_id, transcript) |> unnest_tokens(word, transcript)
text_features <- tokens |>
  group_by(clip_id) |>
  summarise(word_count = n(),
            issue_words = sum(word %in% issue_dictionary$word))
issue_counts <- tokens |>
  inner_join(issue_dictionary, by = "word") |>
  count(clip_id, issue) |>
  pivot_wider(names_from = issue, values_from = n, values_fill = 0, names_prefix = "words_")
text_features <- text_features |>
  left_join(issue_counts, by = "clip_id") |>
  left_join(hedge_counts, by = "clip_id")
for (column in paste0("words_", unique(issue_dictionary$issue))) {
  if (!column %in% names(text_features)) text_features[[column]] <- 0L
}
# The loop adds a 0 column for any issue whose words never appear in any clip.
text_features <- text_features |>
  mutate(across(starts_with("words_"), ~ coalesce(.x, 0L)),
         hedges_per_100 = 100 * hedges / word_count,
         issue_words_per_100 = 100 * issue_words / word_count)
text_features

# DOES THE DICTIONARY AGREE WITH YOUR HEARING CODING?
issue_check <- clips |> select(clip_id, issue_area) |>
  left_join(text_features, by = "clip_id") |>
  group_by(issue_area) |>
  summarise(clips = n(), across(starts_with("words_"), ~ mean(100 * .x / word_count)))
issue_check
# Issue words per 100 words, by the issue_area you coded for each hearing.
# EXPECT: each row's largest value is in its own column (economy hearings -> words_economy).
# If not, check the coding or the word lists. "security" also matches "Social Security";
# "drug" also matches drug enforcement: read a few matches before trusting a column.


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
# rms_mean is kept as a recording-level CHECK only and is not analyzed: it depends on
# each hearing's microphone and level, so it is not comparable across hearings.
# mean_pause_sec is NaN when a clip has no pause >= 0.3 s: listen to that clip.


# P-6 | PITCH: TYPICAL PITCH AND PITCH VARIATION, RELATIVE TO EACH SPEAKER --
# 70-400 Hz covers typical adult male and female speaking voices.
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
# Men's voices are lower than women's for physical reasons, so raw Hz would just
# show sex differences in anatomy. Semitones (st) RELATIVE to each speaker's own
# median put everyone on the same scale: +2 st = two piano keys above their usual pitch.
speaker_baseline <- pitch_frames |> group_by(speaker) |>
  summarise(speaker_median_hz = median(pitch_hz))
pitch_frames <- pitch_frames |>
  left_join(speaker_baseline, by = "speaker") |>
  mutate(st = 12 * log2(pitch_hz / speaker_median_hz))

# OCTAVE ERRORS: the tracker sometimes jumps to half or double the true pitch,
# i.e. about 12 st away. One such frame inflates an SD a lot, so frames more than
# one octave from the speaker's own median are dropped. Report the share dropped.
octave_check <- pitch_frames |>
  summarise(frames = n(), dropped = sum(abs(st) > 12), pct_dropped = 100 * dropped / frames)
octave_check
pitch_frames <- pitch_frames |> filter(abs(st) <= 12)

voice_results <- pitch_frames |>
  group_by(clip_id) |>
  summarise(pitch_median_hz = median(pitch_hz),
            pitch_rel_st = median(st),          # this clip vs. the speaker's usual pitch
            pitch_spread_st = sd(st),           # how much pitch moves: expressiveness
            pitch_iqr_st = IQR(st),             # robustness check for pitch_spread_st
            voiced_frames = n())
voice_results
# pitch_rel_st compares one person's clips with each other (e.g. by issue).
# pitch_spread_st is comparable ACROSS people because it is in semitones.
# If pitch_spread_st and pitch_iqr_st tell different stories, say so on the poster.


# P-6b | IMAGES: FACE SIZE, POSITION AND BRIGHTNESS IN EACH FRAME (WEEK 11) ---
# Each clip has ONE still frame, taken from the hearing video at the middle of the clip.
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
# NA face size = no face detected (W11A-6). largest_share = 1 when only one box.
# Brightness depends on each committee room's lighting, so treat it as a check, not a result.

# CHECK BY EYE, as in W11B-5: the largest box is the face NEAREST the camera,
# which may be the witness, a staffer, or a false positive (the W11 "sleeve").
if (!file.exists("data/frame_checks.csv")) {
  write.csv(data.frame(clip_id = clips$clip_id, largest_is_speaker = ""),
            "data/frame_checks.csv", row.names = FALSE)
  message("Open data/frame_checks.csv. For each clip, run the viewer below and write",
          " yes or no in largest_is_speaker: is the red box the legislator's face?")
}
view_id <- clips$clip_id[1]   # change to each clip_id in turn
picture <- image_scale(image_read(clips$frame_file[clips$clip_id == view_id]), "640x640>")
largest <- image_detect_faces(picture)$detections |> mutate(area = width * height) |>
  slice_max(area, n = 1, with_ties = FALSE)
marked_picture <- image_draw(picture)
with(largest, rect(x, y, x + width, y + height, border = "red", lwd = 4))
dev.off()
plot(marked_picture)
title(main = paste(view_id, "| is the red box the legislator?"))
# No red box = no face detected: write no.

frame_checks <- read.csv("data/frame_checks.csv")
count(frame_checks, largest_is_speaker)
# EXPECT before analysis: every clip yes or no. Face size is analyzed ONLY for "yes":
# that is the camera's framing of the legislator, not of whoever is nearest.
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
         gender = factor(gender, levels = c("man", "woman")))
research |> select(clip_id, speaker, gender, issue_area, words_per_min, pause_pct,
                   mean_pause_sec, pitch_spread_st, pitch_rel_st, hedges_per_100,
                   speaker_face_pct, position)
write.csv(research, "outputs/research_data.csv", row.names = FALSE)
# EXPECT: one row per clip, no NA in gender or the measure columns. An NA in
# mean_pause_sec means no pause >= 0.3 s was found: listen to that clip.


# P-8 | COMPARE WOMEN AND MEN: EACH PERSON COUNTS ONCE ---------------------
# Clips are nested in speakers. Average within each person first, then compare groups,
# so a legislator with three clips does not count three times.
speakers <- research |>
  group_by(speaker, gender, party) |>
  summarise(clips = n(),
            words_per_min = mean(words_per_min), pause_pct = mean(pause_pct),
            mean_pause_sec = mean(mean_pause_sec, na.rm = TRUE),
            pitch_spread_st = mean(pitch_spread_st),
            pitch_iqr_st = mean(pitch_iqr_st),
            hedges_per_100 = mean(hedges_per_100),
            frames_checked = sum(largest_is_speaker %in% "yes"),
            face_pct = mean(speaker_face_pct, na.rm = TRUE),
            centered = mean(position[largest_is_speaker %in% "yes"] == "center"),
            .groups = "drop") |>
  mutate(mean_pause_sec = ifelse(is.nan(mean_pause_sec), NA, mean_pause_sec),
         face_pct = ifelse(frames_checked == 0, NA, face_pct),
         centered = ifelse(frames_checked == 0, NA, centered))
gender_summary <- speakers |>
  group_by(gender) |>
  summarise(speakers = n(), clips = sum(clips),
            mean_wpm = mean(words_per_min), sd_wpm = sd(words_per_min),
            mean_pause_pct = mean(pause_pct),
            mean_pause_sec = mean(mean_pause_sec, na.rm = TRUE),
            mean_pitch_spread_st = mean(pitch_spread_st),
            mean_pitch_iqr_st = mean(pitch_iqr_st),
            mean_hedges_per_100 = mean(hedges_per_100),
            speakers_with_frame = sum(!is.na(face_pct)),
            mean_face_pct = mean(face_pct, na.rm = TRUE),
            share_centered = mean(centered, na.rm = TRUE))
gender_summary
# na.rm = TRUE: one speaker with no detected pause no longer turns a group mean into NaN.
# speakers_with_frame: legislators with at least one checked frame. Report it next to
# mean_face_pct, because face size is only available for those people.

# POSTER FIGURE 1: one dot per legislator, four delivery measures.
fig1_data <- speakers |>
  pivot_longer(c(words_per_min, pause_pct, mean_pause_sec, pitch_spread_st),
               names_to = "measure", values_to = "value") |>
  filter(!is.na(value)) |>
  mutate(measure = recode(measure,
    words_per_min = "Speech rate (words/min)", pause_pct = "Pause time (% of clip)",
    mean_pause_sec = "Mean pause (s)", pitch_spread_st = "Pitch variation (semitones)"))
fig1 <- ggplot(fig1_data, aes(gender, value)) +
  geom_boxplot(fill = "grey90", outlier.shape = NA, width = 0.5) +
  geom_point(aes(color = party), position = position_jitter(width = 0.1, seed = 4130),
             size = 2.5, alpha = 0.8) +
  facet_wrap(~ measure, scales = "free_y") +
  scale_color_manual(values = c(D = "#2166ac", R = "#b2182b", I = "grey40")) +
  labs(x = NULL, y = NULL, color = "Party") +   # the poster heading carries the title
  theme_minimal(base_size = 20)
fig1
ggsave("outputs/fig1_delivery_by_gender.png", fig1, width = 9, height = 5.2, dpi = 300)


# P-9 | DOES DELIVERY CHANGE WITH THE ISSUE? ------------------------------
issue_labels <- function(x) recode(x, economy = "Economy",
                                   education_family = "Education\n& family",
                                   health = "Health", security = "Security")
# recode() leaves any other issue name unchanged, so no label goes blank.

# Relative pitch only means something for people heard on 2+ issues: a legislator
# whose clips are all on one issue sits near 0 there by construction.
multi_issue <- research |> group_by(speaker) |>
  summarise(issues = n_distinct(issue_area)) |> filter(issues >= 2)
speaker_issue <- research |>
  filter(speaker %in% multi_issue$speaker) |>
  group_by(speaker, gender, party, issue_area) |>
  summarise(clips = n(), pitch_rel_st = mean(pitch_rel_st),
            words_per_min = mean(words_per_min), pause_pct = mean(pause_pct),
            .groups = "drop")
issue_summary <- speaker_issue |>
  group_by(issue_area, gender) |>
  summarise(speakers = n(), clips = sum(clips),
            mean_pitch_rel_st = mean(pitch_rel_st),
            mean_wpm = mean(words_per_min), mean_pause_pct = mean(pause_pct),
            .groups = "drop")
nrow(multi_issue)
issue_summary
# One value per legislator per issue (each person counts once per issue), only for the
# nrow(multi_issue) legislators heard on 2+ issues. Report that number with Figure 2.
# pitch_rel_st > 0: the person speaks higher than their own usual pitch on this issue.

# POSTER FIGURE 2: relative pitch by issue area.
fig2 <- ggplot(speaker_issue, aes(issue_area, pitch_rel_st, color = gender)) +
  geom_hline(yintercept = 0, linetype = 2, color = "grey50") +
  geom_point(position = position_dodge(width = 0.5), size = 2.5, alpha = 0.8) +
  stat_summary(fun = mean, geom = "crossbar", width = 0.4,
               position = position_dodge(width = 0.5)) +
  scale_color_manual(values = c(man = "#5e3c99", woman = "#e66101")) +
  labs(x = NULL, y = "Semitones vs. own median", color = NULL) +
  scale_x_discrete(labels = issue_labels) +
  theme_minimal(base_size = 20)
fig2
ggsave("outputs/fig2_pitch_by_issue.png", fig2, width = 9, height = 4.4, dpi = 300)

# H3: DOES THE GENDER DIFFERENCE SHRINK ON EDUCATION/FAMILY?
# Speaker level within each issue, then women's mean minus men's mean per issue.
issue_gaps <- research |>
  group_by(issue_area, speaker, gender) |>
  summarise(pause_pct = mean(pause_pct),
            mean_pause_sec = mean(mean_pause_sec, na.rm = TRUE),
            pitch_spread_st = mean(pitch_spread_st), .groups = "drop") |>
  group_by(issue_area, gender) |>
  summarise(speakers = n(), pause_pct = mean(pause_pct),
            mean_pause_sec = mean(mean_pause_sec, na.rm = TRUE),
            pitch_spread_st = mean(pitch_spread_st), .groups = "drop") |>
  pivot_wider(names_from = gender,
              values_from = c(speakers, pause_pct, mean_pause_sec, pitch_spread_st)) |>
  mutate(gap_pause_pct = pause_pct_woman - pause_pct_man,
         gap_mean_pause_sec = mean_pause_sec_woman - mean_pause_sec_man,
         gap_pitch_spread_st = pitch_spread_st_woman - pitch_spread_st_man,
         womens_issue = issue_area == "education_family")
issue_gaps |> select(issue_area, womens_issue, speakers_man, speakers_woman,
                     gap_pause_pct, gap_mean_pause_sec, gap_pitch_spread_st)
# H3 expects the gaps to be closer to 0 on education_family than on the other issues.
# Each issue has few speakers per gender: describe the pattern; don't test it.


# P-9b | CAMERA FRAMING: HOW CLOSE IS THE SHOT? -----------------------------
framing_data <- filter(speakers, !is.na(face_pct))
# POSTER FIGURE 3: one dot per legislator; face size = their face box as % of the frame.
fig3 <- ggplot(framing_data, aes(gender, face_pct)) +
  geom_boxplot(fill = "grey90", outlier.shape = NA, width = 0.5) +
  geom_point(aes(color = party), position = position_jitter(width = 0.1, seed = 4130),
             size = 3, alpha = 0.8) +
  scale_color_manual(values = c(D = "#2166ac", R = "#b2182b", I = "grey40")) +
  coord_flip() +
  labs(x = NULL, y = "Legislator's face box (% of frame)", color = "Party") +
  theme_minimal(base_size = 20)
fig3
ggsave("outputs/fig3_framing_by_gender.png", fig3, width = 9, height = 3.2, dpi = 300)
# Larger = tighter close-up. This describes the CAMERA operator's choices (C-SPAN or the
# committee), not the legislator's behaviour. Show one example frame on the poster.


# P-10 | LISTEN: CONNECT THE NUMBERS TO THE VOICES --------------------------
fastest <- research |> slice_max(words_per_min, n = 1, with_ties = FALSE)
slowest <- research |> slice_min(words_per_min, n = 1, with_ties = FALSE)
html_print(tagList(
  tags$h3(paste0("Fastest: ", fastest$speaker, " (", round(fastest$words_per_min), " words/min)")),
  tags$p(fastest$transcript),
  tags$audio(controls = NA, src = dataURI(file = fastest$audio_file, mime = "audio/wav")),
  tags$h3(paste0("Slowest: ", slowest$speaker, " (", round(slowest$words_per_min), " words/min)")),
  tags$p(slowest$transcript),
  tags$audio(controls = NA, src = dataURI(file = slowest$audio_file, mime = "audio/wav"))
))
# Use these two as the "hear the difference" examples on the poster (QR code to clips).
# To hear any clip while checking transcripts or choosing keep_from/keep_to seconds:
# html_print(tags$audio(controls = NA, src = dataURI(file = "data/audio/c01.wav", mime = "audio/wav")))


# P-11 | REGRESSION: GENDER DIFFERENCE, HOLDING PARTY CONSTANT ---------------
# Speaker level (one row per legislator), as in W11B-9: lm() expresses a mean difference.
# One model per outcome, the same formula each time; the loop collects the results.
# H1 -> pause_pct and mean_pause_sec; H2 -> pitch_spread_st; Q4 -> face_pct.
outcomes <- c("words_per_min", "pause_pct", "mean_pause_sec", "pitch_spread_st",
              "hedges_per_100", "face_pct")
model_table <- data.frame()
for (outcome in outcomes) {
  model <- lm(as.formula(paste(outcome, "~ gender + party")), data = speakers)
  one_model <- data.frame(outcome = outcome, term = names(coef(model)),
                          estimate = coef(model), conf.low = confint(model)[, 1],
                          conf.high = confint(model)[, 2], n = nobs(model))
  model_table <- bind_rows(model_table, one_model)
}
rownames(model_table) <- NULL
model_table |> filter(term == "genderwoman")
# genderwoman = women's mean minus men's mean, among legislators of the same party.
# lm() drops legislators with NA (no checked frame, no detected pause), so n varies.
# With ~30 people, intervals will be wide: report them, and describe, don't overclaim.
# These are associations in the hearings we chose, not effects of gender in general.


# P-12 | SAVE EVERYTHING FOR THE POSTER -----------------------------------
write.csv(speakers, "outputs/speaker_summary.csv", row.names = FALSE)
write.csv(gender_summary, "outputs/gender_summary.csv", row.names = FALSE)
write.csv(issue_summary, "outputs/issue_summary.csv", row.names = FALSE)
write.csv(issue_gaps, "outputs/issue_gaps.csv", row.names = FALSE)
write.csv(issue_check, "outputs/issue_dictionary_check.csv", row.names = FALSE)
write.csv(model_table, "outputs/model_table.csv", row.names = FALSE)
write.csv(corrections, "outputs/transcript_corrections.csv", row.names = FALSE)
write.csv(octave_check, "outputs/pitch_octave_check.csv", row.names = FALSE)
# Example frame for the poster: the checked frame with the tightest close-up, box drawn.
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
writeLines(paste0(example$speaker, ", ", example$hearing_title, " (", example$hearing_date,
                  "). Face box = ", round(example$largest_face_pct, 1), "% of frame."),
           "outputs/example_frame_caption.txt")

# For the website: the two "hear the difference" clips from P-10, with a label each.
file.copy(fastest$audio_file, "outputs/listen_fastest.wav", overwrite = TRUE)
file.copy(slowest$audio_file, "outputs/listen_slowest.wav", overwrite = TRUE)
writeLines(paste0(fastest$speaker, " (", fastest$party, "), ", fastest$hearing_title, ": ",
                  round(fastest$words_per_min), " words per minute"), "outputs/listen_fastest.txt")
writeLines(paste0(slowest$speaker, " (", slowest$party, "), ", slowest$hearing_title, ": ",
                  round(slowest$words_per_min), " words per minute"), "outputs/listen_slowest.txt")
# To update the website: render poster.qmd, then copy poster.html into the website's
# congress-voice/ folder and everything in outputs/ into congress-voice/outputs/.
# Render the website and push: the figures and audio players appear on Research.
# Poster checklist: question, how clips were chosen (table of hearings), Figure 1,
# Figure 2 (with the number of multi-issue legislators), issue_gaps for H3,
# model_table rows for genderwoman, two clips to hear, word lists, limits:
# - transcription errors: words_corrected from transcript_corrections.csv
# - pause detection counts silence from any source; clips trimmed to the legislator (P-2b)
# - pitch tracking can jump an octave: pct_dropped from pitch_octave_check.csv
# - RMS and face size depend on each room's microphones and camera setup
# - small, non-random sample of hearings and legislators
# - face detector misses and false positives; one frame per clip; framing reflects the
#   camera operator, not the legislator
