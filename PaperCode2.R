rm(list = ls())
set.seed(12345)

library(jsonlite)
library(digest)
library(textreuse)
library(dplyr)
library(ggplot2)
library(tidyr)
library(igraph)

### ------ Load data & flatten data ------ ###
data <- fromJSON("C:/Users/camie/OneDrive - Erasmus University Rotterdam/Documents/Computer Science/Paper Computer Science/TVs-all-merged.json", simplifyVector = FALSE)
titles <- sapply(data, function(x) x[[1]]$title)

# Flatten data; do not sort on modelID
allTVs <- list()
counter <- 1

# Loop through all modelIDs in data
for (modelID in names(data)) {
  modelIDproducts <- data[[modelID]]
  
  # Loop through all products in modelID
  for (modelIDproduct in modelIDproducts) {
    # Add modelID to product for evaluation later
    modelIDproduct$modelID <- modelID
    
    allTVs[[counter]] <- modelIDproduct
    counter <- counter + 1
    }
}


### ------ Clean data ------ ###
# Function to clean titles
clean_titles <- function(text) {
  # Convert to lowercase letters, delete everything that is not letters & digits, only single spaces, trimming white space
  text <- tolower(text)
  text <- gsub("-", "", text)
  text <- gsub("[^a-z0-9 ]", " ", text)
  text <- gsub("\\s+", " ", text)
  text <- trimws(text)
  text <- tolower(text)
  
  # Define words to remove: shop names & spam words (word that do not matter)
  wordsToRemove <- c(
    # Shop Names
    "newegg.com", "newegg", "best buy", "bestbuy.com", "bestbuy", 
    "amazon.com", "amazon", "thenerds.net", "thenerds",
    # Spam
    "refurbished", "refurb", "class", "diagonal", "diag", 
    "model", "sku", "hdtv", "tv", "ledlcd", "with", "series"
  )
  
  # Create a pattern to find these exact words (avoiding partial matches like 'tv' inside 'tvstand')
  combinedPattern <- paste0("\\b(", paste(wordsToRemove, collapse="|"), ")\\b")
  
  # Remove all those words from the title
  text <- gsub(combinedPattern, " ", text)
  
  # Normalize units (inches and hertz)
  text <- gsub('"', " inch ", text)
  text <- gsub("inches", " inch ", text, ignore.case=TRUE)
  text <- gsub("inch", " inch ", text, ignore.case=TRUE)
  text <- gsub("-inch", " inch ", text, ignore.case=TRUE)
  text <- gsub("inch", " inch ", text, ignore.case=TRUE)
  
  text <- gsub("hertz", " hz ", text, ignore.case=TRUE)
  text <- gsub("-hz", " hz ", text, ignore.case=TRUE)
  text <- gsub("\\bhz\\b", " hz ", text, ignore.case=TRUE)
  text <- gsub("hz", " hz ", text, ignore.case=TRUE)
  
  text <- gsub("[^a-z0-9]+inch", " inch", text, ignore.case=TRUE)
  text <- gsub("[^a-z0-9]+hz", " hz", text, ignore.case=TRUE)
  
  # Delete everything that is not letters & digits, only single spaces, trimming white space
  text <- gsub("-", "", text)
  text <- gsub("[^a-z0-9 ]", " ", text)
  text <- gsub("\\s+", " ", text)
  text <- trimws(text)
  
  return(text)
}

# Clean actual titles
for (i in 1:length(allTVs)) {
  # Apply cleaning and store cleaned title
  allTVs[[i]]$cleanedTitle <- clean_titles(allTVs[[i]]$title)
}


### ------ Make model words ------ ###
makeModelWords <- function(text) {
  # Split string by spaces into a vector of words
  words <- unlist(strsplit(text, "\\s+"))
  
  # Filter out empty strings that might result from multiple spaces
  words <- words[nchar(words) > 0]
  
  return(words)
}

# Extract model words for all TVs
allModelWords <- list()

for (i in 1:length(allTVs)) {
  tv <- allTVs[[i]]
  
  # Get model words from cleaned title
  modelWords <- makeModelWords(tv$cleanedTitle)
  allModelWords[[i]] <- modelWords
}


### ------ Analyze key-value pairs ------ ###
# Count how often each key appears
keyCounts <- list()

for (i in 1:length(allTVs)) {
  tv <- allTVs[[i]]
  
  # Certain tv needs to contain at least some keys
  if (!is.null(tv$featuresMap)) {
    keyNames <- names(tv$featuresMap)
    
    # Loop over all the keys for a certain tv
    for (key in keyNames) {
      keyLowercase <- tolower(key)
      
      # If it is first time we see a key need to initialize it
      if (is.null(keyCounts[[keyLowercase]])) {
        keyCounts[[keyLowercase]] <- 0
      }
      
      # Add key to the total count
      keyCounts[[keyLowercase]] <- keyCounts[[keyLowercase]] + 1
    }
  }
}

# Sort keys by frequency, without losing the key-value pairs
keyNames <- names(keyCounts)
keyFrequencies <- unlist(keyCounts)
# Put both key names and frequencies in sorted order
sortedOrder <- order(keyFrequencies, decreasing = TRUE)
keyNames <- keyNames[sortedOrder]
keyFrequencies <- keyFrequencies[sortedOrder]

# For top (20) frequent keys, count unique values
topKeys <- keyNames[1:min(20, length(keyNames))]
selectedKeys <- c()

# Loop through all top keys
for (key in topKeys) {
  # Collect all values for this key
  allValuesKey <- c()
  
  # Loop through all tv's
  for (i in 1:length(allTVs)) {
    tv <- allTVs[[i]]
    
    if (!is.null(tv$featuresMap)) {
      # Loop through the keys of a certain tv (if it has any)
      for (featureKey in names(tv$featuresMap)) {
        
        # Find matching key in all keys of a tv
        if (tolower(featureKey) == key) {
          valueMatchedKey <- tv$featuresMap[[featureKey]]
          
          # If there is an actual value of they key, clean and add to all key values
          if (!is.null(valueMatchedKey)) {
            valueCleaned <- tolower(as.character(valueMatchedKey))
            valueCleaned <- gsub("[^a-z0-9]", "", valueCleaned)
            
            if (nchar(valueCleaned) > 0) {
              allValuesKey <- c(allValuesKey, valueCleaned)
            }
          }
          break
        }
      }
    }
  }
  
  # Calculate statistics
  keyFreq <- keyCounts[[key]]
  keyPercentage <- round(100 * keyFreq / length(allTVs), 1)
  allDistinctValuesKey <- length(unique(allValuesKey))
  
  if (allDistinctValuesKey >= 10) {
    selectedKeys <- c(selectedKeys, key)
    cat(key, keyFreq, keyPercentage, allDistinctValuesKey, "\n")
  }
}


### ------ Extract key-value pairs from selectedKeys ------ ###
# Function to extract key-value pairs for one TV
extract_kvp <- function(tv, selectedKeys) {
  kvp <- c()
  
  # Check if TV has features
  if (!is.null(tv$featuresMap)) {
    
    # Loop through all features in this TV
    for (featureKey in names(tv$featuresMap)) {
      keyLowercase <- tolower(featureKey)
      
      # Check if this key is in our selected keys
      if (keyLowercase %in% selectedKeys) {
        value <- tv$featuresMap[[featureKey]]
        
        # Clean the value using the SAME function as titles
        if (!is.null(value)) {
          valueCleaned <- clean_titles(as.character(value))
          
          # If value is not empty, create key-value pair
          if (nchar(valueCleaned) > 0) {
            keyValuePair <- paste0(keyLowercase, ":", valueCleaned)
            kvp <- c(kvp, keyValuePair)
          }
        }
      }
    }
  }
  
  return(kvp)
}

# Extract key-value pairs for all TVs
allKVPs <- list()

for (i in 1:length(allTVs)) {
  tv <- allTVs[[i]]
  kvp <- extract_kvp(tv, selectedKeys)
  allKVPs[[i]] <- kvp
}


### ------ Create weighted shingles ------ ###
# Function to create weighted shingles for one TV
createShingles <- function(modelWords, kvps, boostWeight = 15) {
  finalShingles <- c()
  
  # Loop through all model words from the title
  for (word in modelWords) {
    # Check if word is alphanumeric and is not a common specs
    isAlphanumeric <- grepl("[a-z]", word) && grepl("[0-9]", word)
    isSpec <- word %in% c("1080p", "720p", "480p", "3d", "2d", "4k", 
                          "60hz", "120hz", "240hz", "600hz", "50hz", "led", "lcd")
    
    # If the word is a model id, add it multiple times (weighted shingles) 
    if (isAlphanumeric && !isSpec) {
      weightedVersions <- paste0(word, "_w", 1:boostWeight)
      finalShingles <- c(finalShingles, weightedVersions)
    } else {
      # Normal word, so add it once.
      finalShingles <- c(finalShingles, word)
    }
  }
  
  # Add Key-Value Pairs
  if (length(kvps) > 0) {
    finalShingles <- c(finalShingles, kvps)
  }
  
  return(finalShingles)
}

# Create shingles for all TVs
allShingles <- list()
boostWeight <- 15

for (i in 1:length(allTVs)) {
  modelWords <- allModelWords[[i]]
  kvps <- allKVPs[[i]]
  
  # Create the final weighted shingles list
  shingles <- createShingles(modelWords, kvps, boostWeight)
  allShingles[[i]] <- shingles
}


### ------ MinHashing ------ ###
# Setup MinHash parameters
hashCount <- 100
makeMinHash <- minhash_generator(n = hashCount, seed = 12345)

# Create signatures for all TVs
signatures <- list()

for (i in 1:length(allShingles)) {
  shingles <- allShingles[[i]]
  
  # If TV has no shingles, store with infinity
  if (length(shingles) == 0) {
    signatures[[i]] <- rep(Inf, hashCount)
  } else {
    # Generate MinHash signature
    signatures[[i]] <- makeMinHash(shingles)
  }
}


### ------ LSH ------ ###
# LSH parameters & initialization
numBands <- 25
rowsPerBand <- hashCount / numBands
candidatePairs <- list()
pairCounter <- 1

# Create empty buckets for each band
bandBuckets <- list()
# Initialize an empty list for each band
for (band in 1:numBands) {
  bandBuckets[[band]] <- list()
}

# Loop through each TV
for (i in 1:length(signatures)) {
  signature <- signatures[[i]]
  
  # Loop through each band
  for (band in 1:numBands) {
    # Get the part of signature for this band
    startRow <- (band - 1) * rowsPerBand + 1
    endRow <- band * rowsPerBand
    bandSignature <- signature[startRow:endRow]
    
    # Hash this band's signature to get a bucket ID
    bandString <- paste(bandSignature, collapse = "_")
    bucketHash <- digest(bandString, algo = "md5")
    
    # Check if any other TVs have already landed in this bucket
    if (is.null(bandBuckets[[band]][[bucketHash]])) {
      # If the bucket does not exist yet, create bucket
      bandBuckets[[band]][[bucketHash]] <- c(i)
    } else {
      # Get Tvs with the same bands
      candidatesAlready <- bandBuckets[[band]][[bucketHash]]
      # Record candidate pairs
      for (j in candidatesAlready) {
        if (i < j) {
          candidatePairs[[pairCounter]] <- c(i, j)
        } else {
          candidatePairs[[pairCounter]] <- c(j, i)
        }
        pairCounter <- pairCounter + 1
      }
      # Add the current TV to the bucket
      bandBuckets[[band]][[bucketHash]] <- c(candidatesAlready, i)
    }
  }
}


### ------ Calculate similarity for candidate pairs ------ ###
# Remove duplicates and convert to matrix
candidatePairs <- unique(do.call(rbind, candidatePairs))

# Create a vector to store similarity for each pair
similarities <- numeric(nrow(candidatePairs))

# Loop through each candidate pair
for (i in 1:nrow(candidatePairs)) {
  # Get the two TV indices
  tv1Index <- candidatePairs[i, 1]
  tv2Index <- candidatePairs[i, 2]
  
  # Get their MinHash signatures
  sig1 <- signatures[[tv1Index]]
  sig2 <- signatures[[tv2Index]]
  
  # Calculate how many hash values match
  matches <- sum(sig1 == sig2)
  
  # Jaccard similarity estimate
  similarity <- matches / hashCount
  
  # Store similarity
  similarities[i] <- similarity
}


### ------ Calculate Total Real Duplicates ------ ###
# Extract all modelIDs
allModelIDs <- c()

# Loop through every TV in the list
for (i in 1:length(allTVs)) {
  # Extract the ID and add it to the vector
  allModelIDs[i] <- allTVs[[i]]$modelID
}

# Count how many products exist for each modelID
IDcounts <- table(allModelIDs)

# Calculate total duplicate pairs
totalRealDuplicates <- sum(choose(IDcounts, 2))


### ------ Evaluate Performance (No bootstraps) ------ ###
# Initialize 
threshold <- 0.5
TP <- 0
FP <- 0

# Filter candidates based on threshold
predictedDuplicatesIndices <- which(similarities >= threshold)
predictedPairs <- candidatePairs[predictedDuplicatesIndices, ]

# If we predicted any duplicates, check them
if (length(predictedDuplicatesIndices) > 0) {
  
  # Loop through predicted pairs
  for (r in 1:nrow(predictedPairs)) {
    # Get the index of the two TVs
    idx1 <- predictedPairs[r, 1]
    idx2 <- predictedPairs[r, 2]
    
    # Get their Model IDs
    model1 <- allTVs[[idx1]]$modelID
    model2 <- allTVs[[idx2]]$modelID
    
    # Check if they are the same
    if (model1 == model2) {
      TP <- TP + 1
    } else {
      FP <- FP + 1
    }
  }
}

### Calculate Metrics
# Pair Quality
pairQuality <- 0
if ((TP + FP) > 0) {
  pairQuality <- TP / (TP + FP)
}

# Pair Completeness
pairCompleteness <- 0
if (totalRealDuplicates > 0) {
  pairCompleteness <- TP / totalRealDuplicates
}

# F1-Measure
f1_measure <- 0
if ((pairQuality + pairCompleteness) > 0) {
  f1_measure <- (2 * pairQuality * pairCompleteness) / (pairQuality + pairCompleteness)
}

### Output Results
cat("True Positives:", TP, "\n")
cat("False Positives:", FP, "\n")
cat("Pair Quality:", round(pairQuality, 4), "\n")
cat("Pair Completeness:", round(pairCompleteness, 4), "\n")
cat("F1-Measure:", round(f1_measure, 4), "\n")


### ------ Bootstrap Loop ------ ###
# Helper function: runs LSH on a subset of the data and returns candidate pairs
getCandidatesSubset <- function(indices, signatures, numBands, rowsPerBand) {
  subsetSignatures <- signatures[indices]
  
  # Create empty buckets for each band
  bandBuckets <- list()
  for (b in 1:numBands) bandBuckets[[b]] <- list()
  
  candidatePairsList <- list()
  counter <- 1
  
  # Loop through all items in our subset
  for (k in 1:length(indices)) {
    origIdx <- indices[k]
    sig <- subsetSignatures[[k]]
    
    # Skip if signature is missing
    if(any(is.na(sig))) next 
    
    # Hash each band of the signature
    for (band in 1:numBands) {
      startRow <- (band - 1) * rowsPerBand + 1
      endRow <- min(startRow + rowsPerBand - 1, length(sig))
      
      if(startRow > endRow) next
      
      # Hash this band's signature to get a bucket ID
      bandString <- paste(sig[startRow:endRow], collapse = "_")
      bucketHash <- digest(bandString, algo = "md5")
      
      # If bucket is empty, add the current item
      if (is.null(bandBuckets[[band]][[bucketHash]])) {
        bandBuckets[[band]][[bucketHash]] <- c(origIdx)
      } else {
        # Bucket is not empty, so candidate found
        existing <- bandBuckets[[band]][[bucketHash]]
        
        # Add all pairs formed with existing items in this bucket
        for (ex in existing) {
          pair <- sort(c(ex, origIdx))
          candidatePairsList[[counter]] <- pair
          counter <- counter + 1
        }
        
        # Add current item to the bucket for future matches
        bandBuckets[[band]][[bucketHash]] <- c(existing, origIdx)
      }
    }
  }
  
  # Return unique candidate pairs or empty matrix
  if (length(candidatePairsList) > 0) {
    candidates <- do.call(rbind, candidatePairsList)
    return(unique(candidates))
  } else {
    return(matrix(ncol=2, nrow=0)) 
  }
}


### ------ Evaluation Parameters ------ ###
target_b <- 25
target_r <- 4
numBootstraps <- 5
final_threshold <- 0.5 

bootstrap_results <- data.frame()


### ------ Bootstrap Loop ------ ###
for (b in 1:numBootstraps) {
  # Bootstrap sampling: train = resampled, test = out-of-bag set
  n <- length(allTVs)
  trainIndices <- sample(1:n, n, replace = TRUE)
  testIndices <- setdiff(1:n, trainIndices)
  
  # Ground truth duplicates in the test set
  testModelIDs <- sapply(allTVs[testIndices], function(x) x$modelID)
  Dn <- sum(choose(table(testModelIDs), 2)) 
  nTest <- length(testIndices)
  totalPossible <- (nTest * (nTest - 1)) / 2
  
  # LSH candidate generation on test subset
  candidates <- getCandidatesSubset(testIndices, signatures, target_b, target_r)
  
  # Raw LSH metrics (before similarity thresholding)
  Nc_raw <- nrow(candidates)
  
  Df_raw <- 0
  if (Nc_raw > 0) {
    for (i in 1:Nc_raw) {
      m1 <- allTVs[[candidates[i, 1]]]$modelID
      m2 <- allTVs[[candidates[i, 2]]]$modelID
      if (m1 == m2) Df_raw <- Df_raw + 1
    }
  }
  
  # Compute MinHash similarities for the candidate pairs
  sims <- numeric(nrow(candidates))
  if (nrow(candidates) > 0) {
    for (i in 1:nrow(candidates)) {
      s1 <- signatures[[candidates[i, 1]]]
      s2 <- signatures[[candidates[i, 2]]]
      valid <- which(!is.na(s1) & !is.na(s2))
      if (length(valid) == 0) sims[i] <- 0 
      else sims[i] <- sum(s1[valid] == s2[valid]) / length(valid)
    }
  }
  
  # Apply similarity threshold
  keepIdx <- which(sims >= final_threshold)
  filteredCandidates <- candidates[keepIdx, , drop = FALSE]
  
  # Graph clustering on filtered candidates
  totalPredictedByCluster <- 0
  Df_final <- 0
  Nc_final <- nrow(filteredCandidates)
  
  if (Nc_final > 0) {
    # Count true positives after filtering
    for (i in 1:Nc_final) {
      m1 <- allTVs[[filteredCandidates[i, 1]]]$modelID
      m2 <- allTVs[[filteredCandidates[i, 2]]]$modelID
      if (m1 == m2) Df_final <- Df_final + 1
    }
    
    # Build graph and extract clusters
    candidatesChar <- matrix(as.character(filteredCandidates), ncol=2)
    g <- graph_from_edgelist(candidatesChar, directed = FALSE)
    clusters <- components(g)
    
    # Convert clusters into predicted duplicate counts
    for (i in 1:clusters$no) {
      memberNames <- names(clusters$membership[clusters$membership == i])
      if (length(memberNames) > 1) {
        clusterSize <- length(memberNames)
        totalPredictedByCluster <- totalPredictedByCluster + (clusterSize * (clusterSize - 1)) / 2
      }
    }
  }
  

  # Efficiency (F1*) using raw LSH candidates
  frac <- Nc_raw / totalPossible
  PQ_raw <- if (Nc_raw > 0) Df_raw / Nc_raw else 0
  PC_raw <- if (Dn > 0) Df_raw / Dn else 0
  F1Star <- if ((PQ_raw + PC_raw) > 0) 2 * PQ_raw * PC_raw / (PQ_raw + PC_raw) else 0
  
  # Standard F1 after clustering
  FP_std <- totalPredictedByCluster - Df_final
  FN_std <- Dn - Df_final 
  
  Prec_Std <- if ((Df_final + FP_std) > 0) Df_final / (Df_final + FP_std) else 0
  Recall_Std <- if ((Df_final + FN_std) > 0) Df_final / (Df_final + FN_std) else 0
  F1_Standard <- if ((Prec_Std + Recall_Std) > 0) 2 * Prec_Std * Recall_Std / (Prec_Std + Recall_Std) else 0
  
  # Store bootstrap results
  
  bootstrap_results <- rbind(bootstrap_results, data.frame(
    Run = b,
    Fraction = frac,
    PQ = PQ_raw,
    PC = PC_raw,
    F1_Star = F1Star,
    Precision_Std = Prec_Std,
    Recall_Std = Recall_Std,
    F1_Standard = F1_Standard
  ))
}

print(round(colMeans(bootstrap_results[, -1]), 4))


### ------ Bootstrap Evaluation (Clustering) ------ ###
# Parameters for the threshold sweep
numBootstraps <- 5
numBandsLoose <- 100
rowsPerBandLoose <- 1
thresholdsToTest <- seq(0.0, 1.0, by = 0.05)

allResults <- data.frame()

for (b in 1:numBootstraps) {
  # Bootstrap split: test set contains the out-of-bag items
  n <- length(allTVs)
  trainIndices <- sample(1:n, n, replace = TRUE)
  testIndices <- setdiff(1:n, trainIndices)
  
  # Ground truth duplicate count in the test set
  testModelIDs <- sapply(allTVs[testIndices], function(x) x$modelID)
  Dn <- sum(choose(table(testModelIDs), 2)) # Total Real Duplicates
  nTest <- length(testIndices)
  totalPossible <- (nTest * (nTest - 1)) / 2
  
  # Run LSH using the loose banding setup
  candidates <- getCandidatesSubset(testIndices, signatures, numBandsLoose, rowsPerBandLoose)
  
  # Compute MinHash similarity for each candidate pair
  sims <- numeric(nrow(candidates))
  if (nrow(candidates) > 0) {
    for (i in 1:nrow(candidates)) {
      s1 <- signatures[[candidates[i, 1]]]
      s2 <- signatures[[candidates[i, 2]]]
      
      valid <- which(!is.na(s1) & !is.na(s2))
      if (length(valid) == 0) sims[i] <- 0 else sims[i] <- sum(s1[valid] == s2[valid]) / length(valid)
    }
  }
  
  # Sweep over similarity thresholds
  for (t in thresholdsToTest) {
    keepIdx <- which(sims >= t)
    Nc <- length(keepIdx)
    
    # Count true positives at this threshold
    Df <- 0
    if (Nc > 0) {
      for (i in keepIdx) {
        m1 <- allTVs[[candidates[i, 1]]]$modelID
        m2 <- allTVs[[candidates[i, 2]]]$modelID
        if (m1 == m2) Df <- Df + 1
      }
    }
    
    # Efficiency metric (F1*) based on filtered LSH candidates
    frac <- Nc / totalPossible
    pq <- if (Nc > 0) Df / Nc else 0
    pc <- if (Dn > 0) Df / Dn else 0
    f1_star <- if ((pq + pc) > 0) 2 * (pq * pc) / (pq + pc) else 0
    
    # Standard pairwise F1 (same values)
    FP <- Nc - Df
    FN <- Dn - Df
    precision <- pq
    recall <- pc
    f1 <- f1_star
    
    # Store results for this threshold
    allResults <- rbind(allResults, data.frame(
      Run = b, 
      Threshold = t, 
      Fraction = frac, 
      PQ = pq, 
      PC = pc, 
      F1_Star = f1_star,
      F1 = f1
    ))
  }
}

### ------ Results and Plotting ------ ###
# Average the results across bootstrap runs
averagedResults <- allResults %>%
  group_by(Threshold) %>%
  summarise(
    AvgFraction = mean(Fraction),
    AvgPQ = mean(PQ),
    AvgPC = mean(PC),
    AvgF1Star = mean(F1_Star),
    AvgF1 = mean(F1)
  )

# Order the results and compute cumulative best curves for plotting
averagedResults <- averagedResults[order(averagedResults$AvgFraction), ]
averagedResults$BestF1Star <- cummax(averagedResults$AvgF1Star)
averagedResults$BestF1 <- cummax(averagedResults$AvgF1)

# Plotting Theme
paperTheme <- theme_bw() + 
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )

# Figure 1: Pair Completeness
p1 <- ggplot(averagedResults, aes(x = AvgFraction, y = AvgPC)) +
  geom_line(linewidth = 1.2, color = "black") +
  labs(x = "Fraction of comparisons", y = "Pair completeness") +
  scale_x_continuous(limits = c(-0.02, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  paperTheme

# Figure 2: Pair Quality
p2 <- ggplot(averagedResults, aes(x = AvgFraction, y = AvgPQ)) +
  geom_line(linewidth = 1.2, color = "black") +
  labs(x = "Fraction of comparisons", y = "Pair quality") +
  scale_x_continuous(limits = c(-0.005, 0.2), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  paperTheme

# Figure 3: F1* Measure
p3 <- ggplot(averagedResults, aes(x = AvgFraction, y = AvgF1Star)) +
  geom_line(linewidth = 1.2, color = "black") +
  scale_x_continuous(limits = c(-0.02, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  paperTheme

# Figure 4: Best Achievable F1
p4 <- ggplot(averagedResults, aes(x = AvgFraction, y = BestF1)) +
  geom_line(linewidth = 1.2, color = "black") +
  scale_x_continuous(limits = c(-0.02, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0, 1.02), expand = c(0, 0)) +
  paperTheme

# Print plots
print(p1)
print(p2)
print(p3)

print(p4)