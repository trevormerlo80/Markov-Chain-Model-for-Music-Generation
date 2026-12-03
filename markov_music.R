suppressWarnings({
library(music)
library(stringr)
library(tidyverse)
library(markovchain)
library(insight)


#With or Without you U2 - Repetitive 4beat D A Bm G
#for (i in 1:16) {
#  for (n in 1:4) {
#    playChord(buildChord("D4", "major"), duration = 0.5)
#    Sys.sleep(0.25)
#  }
#  
#  for (n in 1:4) {
#    playChord(buildChord("A3", "major"), duration = 0.5)
#    Sys.sleep(0.25)
#  }
#  
#  for (n in 1:4) {
#    playChord(buildChord("B3", "minor"), duration = 0.5)
#    Sys.sleep(0.25)
#  }
#  
#  for (n in 1:4) {
#    playChord(buildChord("G3", "major"), duration = 0.5)
#    Sys.sleep(0.25)
#  }
#}

# four chords for U2- "With or Without You" repeated
wowu_chords <- rep(c(
  rep(c("D4"), 4), 
  rep(c("A3"), 4), 
  rep(c("B3"), 4), 
  rep(c("G3"), 4)), 36)

# create bigrams representing transitions between chords (or staying on the same chord)
wowu_bigrams <- data.frame(
  chord1 = wowu_chords[-length(wowu_chords)],
  chord2 = wowu_chords[-1]
)
cat("Bigrams:  \n")
print(head(wowu_bigrams, n=16))

wowu_bigrams_matrix <- wowu_bigrams |> 
  group_by(chord1, chord2) |> 
  count() |> 
  ungroup() |> 
  group_by(chord1) |> 
  mutate(prob = n/sum(n)) |> 
  select(chord1, chord2, prob) |>
  pivot_wider(names_from = chord2, values_from = prob, values_fill = 0)

wowu_bigrams_matrix <- wowu_bigrams_matrix |> 
  ungroup() |> 
  select(-chord1) |> 
  relocate(G3, .after = last_col())

# there are four states in the Markov chain, one for each chord
wowu_states <- c("A3", "B3", "D4", "G3")

row.names(wowu_bigrams_matrix) <- wowu_states

cat("\n\nProbability Matrix:\n")
print(wowu_bigrams_matrix)
  
wowu_markov_chain <- new("markovchain", states = wowu_states, byrow = T, 
                         transitionMatrix = wowu_bigrams_matrix, name = "WOWU")

# run predictions on 64 beats (chords); create a list to play
beats <- 64
set.seed(1)
wowu_predict <- markovchainSequence(n = beats, markovchain = wowu_markov_chain, t0 = "D4")

# uncomment to playback, audio driver isn't good, so we use Midi files later on
#for (i in 1:beats) {
#  playChord(buildChord(wowu_predict[i], "major"), duration = 0.5)
#  Sys.sleep(0.25)
#}
cat("\n\nPredictions (auto-generated song):  \n")
print(wowu_predict)
cat("\n\n")

wowu_chords_short <- rep(c(
  rep(c("D4"), 4), 
  rep(c("A3"), 4), 
  rep(c("B3"), 4), 
  rep(c("G3"), 4)), 4)

for (i in 1:beats) {
  if (wowu_predict[i] == wowu_chords_short[i]) {
    print_color(wowu_predict[i], "green")
  }
  else {
    print_color(wowu_predict[i], "red")
  }
  print_color("-", "black")
}

count = 0
for (j in 1:beats) {
    if (wowu_predict[j] == wowu_chords_short[j]) {
      count <- count + 1
    }
}
cat("\n\n")
print(paste("Accuracy:  ", count/beats))
cat("\n\n")



best_percentage <- 0
best_seed <- 0

for (i in 1:10000) {
  count <- 0
  set.seed(i)
  wowu_seed_predict <- markovchainSequence(n = beats, markovchain = wowu_markov_chain, t0 = "D4")
  
  for (j in 1:beats) {
    if (wowu_seed_predict[j] == wowu_chords_short[j]) {
      count <- count + 1
    }
  }
  #print(paste("Seed: ", i, "Correct: ", count/beats))
  
  if ((count/beats) > best_percentage) {
    best_percentage <- (count/beats)
    best_seed <- i
  }
}

cat("\n\n")
print(paste("Best Seed:", best_seed, ", Correct:", best_percentage))
cat("\n")

set.seed(best_seed)
wowu_predict_best_seed <- markovchainSequence(n = beats, markovchain = wowu_markov_chain, t0 = "D4")

#for (i in 1:beats) {
#  playChord(buildChord(wowu_predict_best_seed[i], "major"), duration = 0.5)
#  Sys.sleep(0.25)
#}

for (i in 1:beats) {
  if (wowu_predict_best_seed[i] == wowu_chords_short[i]) {
    print_color(wowu_predict_best_seed[i], "green")
  }
  else {
    print_color(wowu_predict_best_seed[i], "red")
  }
  print_color("-", "black")
}

cat("\n\n")


############################################################################################################

# NOTE: AI was consulted in the use of the tuneR package to convert our predicted chord pattern into a .wav file

#install.packages("tuneR")
library(tuneR)

# Convert note names to frequencies
note_to_freq <- function(note) {
  notes <- c(
    "C" = 0, "C#" = 1, "D" = 2, "D#" = 3,
    "E" = 4, "F" = 5, "F#" = 6, "G" = 7,
    "G#" = 8, "A" = 9, "A#" = 10, "B" = 11
  )
  
  pitch <- sub("[0-9]", "", note)
  octave <- as.numeric(sub(".*([0-9])$", "\\1", note))
  
  midi_num <- 12 * (octave + 1) + notes[pitch]
  
  440 * 2^((midi_num - 69) / 12)
}

# Audio settings
sample_rate <- 44100
note_duration <- 0.25
volume <- 0.5

# Generate audio for each predicted note
audio <- unlist(lapply(wowu_predict_best_seed, function(note) {
  
  freq <- note_to_freq(note)
  
  t <- seq(
    0, note_duration,
    length.out = sample_rate * note_duration
  )
  
  # Sine wave with fade-in and fade-out
  envelope <- pmin(1, t / 0.015) *
    pmin(1, (note_duration - t) / 0.03)
  
  volume * envelope * sin(2 * pi * freq * t)
}))

# Convert to 16-bit audio
audio <- as.integer(audio * 32767)

# Create WAV file
wav <- Wave(
  left = audio,
  samp.rate = sample_rate,
  bit = 16
)

writeWave(wav, "wowu_generated.wav")


# original wowu generation
audio <- unlist(lapply(wowu_chords_short, function(note) {
  
  freq <- note_to_freq(note)
  
  t <- seq(
    0, note_duration,
    length.out = sample_rate * note_duration
  )
  
  # Sine wave with fade-in and fade-out
  envelope <- pmin(1, t / 0.015) *
    pmin(1, (note_duration - t) / 0.03)
  
  volume * envelope * sin(2 * pi * freq * t)
}))

# Convert to 16-bit audio
audio <- as.integer(audio * 32767)

# Create WAV file
wav <- Wave(
  left = audio,
  samp.rate = sample_rate,
  bit = 16
)

writeWave(wav, "wowu_original_generated.wav")




############################################################################################################
#Random song creation
random_states <- c("C3", "D3", "E3", "F3", "G3", "A3", "B3")

random_bigrams_matrix <-     tibble(c(0.16, 0.14, 0.14, 0.14, 0.14, 0.14, 0.14),
                                    c(0.14, 0.16, 0.14, 0.14, 0.14, 0.14, 0.14),
                                    c(0.14, 0.14, 0.16, 0.14, 0.14, 0.14, 0.14), 
                                    c(0.14, 0.14, 0.14, 0.16, 0.14, 0.14, 0.14), 
                                    c(0.14, 0.14, 0.14, 0.14, 0.16, 0.14, 0.14), 
                                    c(0.14, 0.14, 0.14, 0.14, 0.14, 0.16, 0.14), 
                                    c(0.14, 0.14, 0.14, 0.14, 0.14, 0.14, 0.16))
row.names(random_bigrams_matrix) <- random_states
names(random_bigrams_matrix) <- random_states

random_markov_chain <- new("markovchain", states = random_states, byrow = T, 
                         transitionMatrix = random_bigrams_matrix, name = "RANDOM")

set.seed(1)
random_predict <- markovchainSequence(n = beats, markovchain = random_markov_chain, t0 = "C3")


note_duration <- 0.1
audio <- unlist(lapply(random_predict, function(note) {
  
  freq <- note_to_freq(note)
  
  t <- seq(
    0, note_duration,
    length.out = sample_rate * note_duration
  )
  
  # Sine wave with fade-in and fade-out
  envelope <- pmin(1, t / 0.015) *
    pmin(1, (note_duration - t) / 0.03)
  
  volume * envelope * sin(2 * pi * freq * t)
}))

# Convert to 16-bit audio
audio <- as.integer(audio * 32767)

# Create WAV file
wav <- Wave(
  left = audio,
  samp.rate = sample_rate,
  bit = 16
)

writeWave(wav, "random_generated.wav")

})
