#install.packages("music")
#install.packages("markovchain")
#install.packages("insight")
library(music)
library(stringr)
library(tidyverse)
library(markovchain)
library(insight)


#With or Without you U2 - Repetitive 4beat D A Bm G
for (i in 1:16) {
  for (n in 1:4) {
    playChord(buildChord("D4", "major"), duration = 0.5)
    Sys.sleep(0.25)
  }
  
  for (n in 1:4) {
    playChord(buildChord("A3", "major"), duration = 0.5)
    Sys.sleep(0.25)
  }
  
  for (n in 1:4) {
    playChord(buildChord("B3", "minor"), duration = 0.5)
    Sys.sleep(0.25)
  }
  
  for (n in 1:4) {
    playChord(buildChord("G3", "major"), duration = 0.5)
    Sys.sleep(0.25)
  }
}

wowu_chords <- rep(c(
  rep(c("D4"), 4), 
  rep(c("A3"), 4), 
  rep(c("B3"), 4), 
  rep(c("G3"), 4)), 36)

wowu_bigrams <- data.frame(
  chord1 = wowu_chords[-length(wowu_chords)],
  chord2 = wowu_chords[-1]
)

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

wowu_states <- c("A3", "B3", "D4", "G3")

row.names(wowu_bigrams_matrix) <- wowu_states
  
wowu_markov_chain <- new("markovchain", states = wowu_states, byrow = T, 
                         transitionMatrix = wowu_bigrams_matrix, name = "WOWU")

beats <- 64
set.seed(1)
wowu_predict <- markovchainSequence(n = beats, markovchain = wowu_markov_chain, t0 = "D4")

for (i in 1:beats) {
  playChord(buildChord(wowu_predict[i], "major"), duration = 0.5)
  Sys.sleep(0.25)
}



#Random song creation
random_states <- c("C3", "D3", "E3", "F3", "G3", "A3", "B3")

random_bigrams_matrix <- data_frame(c(0.16, 0.14, 0.14, 0.14, 0.14, 0.14, 0.14),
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

for (i in 1:beats) {
  playChord(buildChord(random_predict[i], "major"), duration = 1)
  Sys.sleep(0.5)
}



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

print(paste("Best Seed:", best_seed, ", Correct:", best_percentage))

set.seed(best_seed)
wowu_predict_best_seed <- markovchainSequence(n = beats, markovchain = wowu_markov_chain, t0 = "D4")

for (i in 1:beats) {
  playChord(buildChord(wowu_predict_best_seed[i], "major"), duration = 0.5)
  Sys.sleep(0.25)
}

for (i in 1:beats) {
  if (wowu_predict_best_seed[i] == wowu_chords_short[i]) {
    print_color(wowu_predict_best_seed[i], "green")
  }
  else {
    print_color(wowu_predict_best_seed[i], "red")
  }
  print_color("-", "black")
}


