library(Biostrings)
library(dplyr)
library(ggplot2)
library(ggseqlogo)






aligned_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/excels/branch/branchaligned.fas"
seqs <- readDNAStringSet(aligned_file)


species_names <- sapply(strsplit(names(seqs), "\\|"), function(x) {
  if (length(x) >= 2) {
    return(x[2])
  } else {
    return(x[1])  # If there is no '|', use the full name
  }
})

sequence_ids <- names(seqs)

species_data <- data.frame(species = species_names, sequence_id = sequence_ids)

species_summary <- species_data %>%
  group_by(species) %>%
  summarise(num_types = n_distinct(sequence_id), .groups = "drop") %>%
  arrange(desc(num_types))  # Sort by number of types (descending)

print(species_summary)

write.csv(species_summary, "species_summary_branch.csv", row.names = FALSE)













# FREQUENCY (MOST TO LEAST)

aligned_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Fasta aligned/aligned_branch.fas"
seqs <- readDNAStringSet(aligned_file)

species_names <- sapply(strsplit(names(seqs), "\\|"), function(x) {
  if (length(x) >= 2) {
    return(x[2])
  } else {
    return(x[1])  # If there is no '|', use the full name
  }
})


species_freq <- table(species_names)

species_freq_sorted <- sort(species_freq, decreasing = TRUE)

cat("Most frequent species (sorted):\n")
print(species_freq_sorted)














# GAP FRQUENCY 

aligned_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/Data/Fasta aligned/aligned_branch.fas"
seqs <- readDNAStringSet(aligned_file)

species_names <- sapply(strsplit(names(seqs), "\\|"), function(x) {
  if (length(x) >= 2) {
    return(x[2])
  } else {
    return(x[1])  # If there is no '|', use the full name
  }
})


# SPECIE
species_of_interest <- "Daphnia magna"                 

# JUST DAPHNIA
seqs_species <- seqs[species_names == species_of_interest]





#ALL DAPHNIA
seqs_species <- seqs[grepl(species_of_interest, species_names, ignore.case = TRUE)]


cat("Sequences found for", species_of_interest, ":", length(seqs_species), "\n")

seqs_mat <- do.call(rbind, strsplit(as.character(seqs_species), split = ""))
seqs_df <- as.data.frame(seqs_mat)

gap_freq <- colSums(seqs_df == "-") / nrow(seqs_df)

gap_plot <- ggplot(data.frame(Position = 1:length(gap_freq), GapFrequency = gap_freq),
                   aes(x = Position, y = GapFrequency)) +
  geom_line(color = "blue", size = 1) +   # Line plot
  theme_minimal() +
  labs(
    title = paste("Gap Frequency Across Alignment for", species_of_interest),
    x = "Alignment Position",
    y = "Gap Frequency"
  ) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10)
  ) +
  scale_x_continuous(breaks = seq(0, length(gap_freq), by = 50)) # add breaks every 50 for readability

print(gap_plot)








# MAKE LOGO (CALCULATE LOW GAP)

seqs_mat <- do.call(rbind, strsplit(as.character(seqs_species), split = ""))
seqs_df <- as.data.frame(seqs_mat)

gap_freq <- colSums(seqs_df == "-") / nrow(seqs_df)

# PARAMETERS
window_size <- 10  

best_start <- 1
lowest_gap_sum <- Inf

for (i in 1:(length(gap_freq) - window_size + 1)) {
  gap_sum <- sum(gap_freq[i:(i + window_size - 1)])
  if (gap_sum < lowest_gap_sum) {
    best_start <- i
    lowest_gap_sum <- gap_sum
  }
}

best_region <- best_start:(best_start + window_size - 1)

cat("Best region starts at position:", best_start, "\n")

seqs_clean_region <- substr(as.character(seqs_species), best_start, best_start + window_size - 1)

ggseqlogo(seqs_clean_region, method = "bits", seq_type = "dna") +
  ggtitle(paste("Sequence Logo (Best Region Starting at Pos", best_start, ")")) +
  theme_minimal()














# CONSENSUS (Manual Daphnia)

aligned_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/aligned_branch.fas"
seqs <- readDNAStringSet(aligned_file)


species_names <- sapply(strsplit(names(seqs), "\\|"), function(x) {
  if (length(x) >= 2) {
    return(x[2])
  } else {
    return(x[1])  # If there is no '|', use the full name
  }
})



# SPECIFIC SPECIES
species_of_interest <- "Daphnia magna"
seqs_species <- seqs[species_names == species_of_interest]

if (length(seqs_species) == 0) {
  stop("No sequences found for species:", species_of_interest)
}

cons_matrix <- consensusMatrix(seqs_species)

if (all(is.na(cons_matrix))) {
  stop("Consensus matrix is empty or malformed.")
}

# MOST FREQUENT BASE AT EACH POSITION
consensus_sequence <- sapply(1:ncol(cons_matrix), function(i) {
  base <- names(which.max(cons_matrix[, i]))  # Get the base with the highest frequency
  return(base)
})

consensus <- DNAString(paste(consensus_sequence, collapse = ""))

cat("Consensus sequence for", species_of_interest, ":\n")
cat(as.character(consensus), "\n")

writeXStringSet(DNAStringSet(consensus), paste0(species_of_interest, "_consensus.fasta"))












# CONSENSUS (consensusString all seq)

aligned_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/aligned_branch.fas"
seqs <- readDNAStringSet(aligned_file)

consensus <- consensusString(seqs, ambiguityMap = "N")

# RANDOM SEQUENCE
random_seq <- sample(seqs, 1)

cat("Randomly selected sequence ID:\n")
cat(names(random_seq), "\n\n")

random_seq_str <- as.character(random_seq)
consensus_str <- as.character(consensus)

if (nchar(random_seq_str) != nchar(consensus_str)) {
  stop("Sequences are not the same length! Check your alignment.")
}

comparison <- strsplit(random_seq_str, "")[[1]] == strsplit(consensus_str, "")[[1]]

# % SIMILARITY
similarity_percentage <- sum(comparison) / length(comparison) * 100

cat("Similarity to consensus: ", round(similarity_percentage, 2), "%\n")








mismatch_positions <- which(!comparison)
cat("Number of differences:", length(mismatch_positions), "\n")
cat("Positions with mismatches:", mismatch_positions, "\n")










# CONSENSUS (consensusString daphnia seq)


aligned_file <- "C:/Users/lenas/OneDrive - Anglia Ruskin University/Documents/Desktop/TFM/aligned_branch.fas"
seqs <- readDNAStringSet(aligned_file)

species_names <- sapply(strsplit(names(seqs), "\\|"), function(x) {
  if (length(x) >= 2) {
    return(x[2])
  } else {
    return(x[1])  # If there is no '|', use the full name
  }
})


# ALL WITH THE NAME DAPHNIA
daphnia_seqs <- seqs[grepl("Daphnia magna", species_names, ignore.case = TRUE)]


# SPECIFIC DAPHNIA
daphnia_seqs <- seqs[species_names == "Daphnia"]


cat("Number of Daphnia sequences:", length(daphnia_seqs), "\n")

daphnia_consensus <- consensusString(daphnia_seqs, ambiguityMap = c("-" = "N"))

random_index <- sample(1:length(daphnia_seqs), 1)
random_seq <- daphnia_seqs[random_index]

cat("\nRandom Daphnia sequence name:\n")
print(names(random_seq))


random_seq_string <- as.character(random_seq)
consensus_string <- as.character(daphnia_consensus)

comparison <- strsplit(random_seq_string, "")[[1]] == strsplit(consensus_string, "")[[1]]

percent_identity <- sum(comparison, na.rm = TRUE) / length(comparison) * 100

cat("\nPercent identity between random sequence and Daphnia consensus:\n")
cat(round(percent_identity, 2), "%\n")












