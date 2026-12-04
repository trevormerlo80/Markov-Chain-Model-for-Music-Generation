# Markov-Chain-Model-for-Music-Generation
A Markov Chain Model trained to predict the chord structure of songs

This project sought to explore the use of Markov Chain Models in the generation of music. To start, we explored the 
'music' package, to determine it's usability in audio output. Though it worked, the output sounded very crunchy/poppy, 
so we converted all output to a .wav file for desired output. 

To train a Markov Chain Model, we decided to start with the song "With or Without You" by U2, as it has a very 
repetitive baseline that would be easily tested. We converted the chord pattern into bigram transitions, and from
that created a probability matrix of the probability each chord would transition to every other chord. We than 
ran the MArkov Chain Model from the 'markovchain' package, and played the results back. In order to get a more 
accurate result, we iterated through 10000 seeds and chose the most accurate to the original. 

For further exploration, we decided to also create a prediction using equal transition probabilities between every 
chord in the c major scale, and also ran a Markov Chain Model on a more complicated song in 'Frame by Frame', by 
King Crimson. Both examples helped us further discover the functionality of Markov Chain Models.

*See 'markov_presentation.odp' for our presentation and sources.

Run the script `markov_music.R` to produce the "With or Without You" wav file and the random C-scale file.  For "Frame by Frame", run `crimson.R`. 
