#install.packages("music")
#install.packages("markovchain")
#install.packages("insight")
library(music)
library(stringr)
library(tidyverse)
library(markovchain)
library(insight)

crim_chords <- c("A3", "F#3", "B3", "F#3", "B3", "C#4", "F#3", "B3", "F#3", "A3")

crim_states <- c("A3", "B3", "C#4", "F#3")

crim_bigrams <- data.frame(
  chord1 = crim_chords[-length(crim_chords)],
  chord2 = crim_chords[-1]
)

crim_bigrams_matrix <- crim_bigrams |> 
  group_by(chord1, chord2) |> 
  count() |> 
  ungroup() |> 
  group_by(chord1) |> 
  mutate(prob = n/sum(n)) |> 
  select(chord1, chord2, prob) |>
  pivot_wider(names_from = chord2, values_from = prob, values_fill = 0)

crim_bigrams_matrix <- crim_bigrams_matrix |> 
  ungroup() |> 
  select(-chord1) |> 
  relocate("B3", .after = last_col()) |> 
  relocate("C#4", .after = last_col()) |> 
  relocate("F#3", .after = last_col())

row.names(crim_bigrams_matrix) <- crim_states


crim_markov_chain <- new("markovchain", states = crim_states, byrow = T, 
                         transitionMatrix = crim_bigrams_matrix, name = "CRIM")

beats <- 64
set.seed(1)
crim_predict <- markovchainSequence(n = beats, markovchain = crim_markov_chain, t0 = "A3")

#for (i in 1:beats) {
#  playNote((crim_predict[i]), 
#           duration = 0.25, 
#           attack.time = 10,
#           inner.release.time = 10)
#  
#  Sys.sleep(0.05)
#}

#for (i in 1:beats) {
#  playChord(buildChord(crim_predict[i], "major"), duration = 0.25)
#  Sys.sleep(0.125)
#}


#for (i in 1:beats) {
#  playNote(
#    crim_predict[i],
#    duration = 1,
#    BPM = 120,
#    oscillator = "sine",
#    sample.rate = 44100,
#    attack.time = 55,
#    inner.release.time = 50,
#    A4 = 440
#  )
#  #Sys.sleep(0.05)
#}


##########################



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
note_duration <- 0.1
volume <- 0.5

# Generate audio for each predicted note
audio <- unlist(lapply(crim_predict, function(note) {
  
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

writeWave(wav, "crim_generated.wav")




# orignal generation
audio <- unlist(lapply(rep(crim_chords, 8), function(note) {
  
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

writeWave(wav, "crim_original_generated.wav")






