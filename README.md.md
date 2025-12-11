**Duplicate Product Detection using MinHash + LSH**

This project implements a scalable method for detecting duplicate products in a large television dataset. The same product often appears in slightly different forms across webshops, so the goal is to match items that refer to the same underlying model without comparing every product to every other one.

The approach combines text cleaning, weighted shingles, MinHash signatures, and Locality-Sensitive Hashing (LSH). A bootstrap evaluation is included to study stability and efficiency.



*Project Structure*

1\. Data Loading \& Cleaning

* Loads the raw JSON dataset of TVs.
* Cleans titles by removing noise words, normalising units, and fixing formatting.
* Extracts model-like words and relevant key–value attributes.



2\. Shingle Construction

* Builds weighted shingles from cleaned titles and selected key–value pairs.
* Model words get extra weight so they have more influence in similarity.



3\. MinHash Signatures

* Creates a 100-dimensional MinHash signature for each product.
* These signatures approximate Jaccard similarity between products.



4\. Locality-Sensitive Hashing (LSH)

* Splits signatures into 25 bands.
* Each band is hashed into a bucket; items sharing a bucket become candidate pairs.
* This reduces the search space by ~99.8%.



5\. Baseline Evaluation

This first part of the script runs the full pipeline without bootstrapping.

It was used to check correctness before adding the full evaluation.

* Computes similarity for all candidate pairs.
* Applies a fixed threshold.
* Compares predictions to ground truth using Pair Quality, Pair Completeness, and F1.



---------------------------------------------------------------------------------------

6\. Bootstrap Evaluation

The second part evaluates how stable and efficient the method is.

Each bootstrap run:

* Draws a bootstrap sample; the out-of-bag items form a test set.
* Runs LSH only on the test subset.
* Computes F1\* (efficiency) on raw LSH output.
* Applies a similarity threshold and clusters the remaining pairs into groups.
* Computes standard Precision, Recall, and F1.

A second bootstrap stage sweeps across similarity thresholds to examine the trade-off between:

* fraction of comparisons performed
* quality of detected duplicates
* F1\* efficiency curves
* plateau behaviour for best achievable F1

The script then produces four plots showing these relationships.



*Outputs*

* Console summary of averaged bootstrap metrics
* F1\*, Pair Quality, Pair Completeness
* Precision, Recall, and F1 after clustering
* Four figures visualising efficiency and accuracy across thresholds
