# Evaluating Convolutional Neural Network Models for Biodiversity Monitoring

This repository contains the data and scripts required to reproduce the methodology and validation results presented in the manuscript: "Evaluating Convolutional Neural Network Models for Biodiversity Monitoring in Tropical Forests".

## Manuscript Summary
We propose a robust **4-stage AI-driven workflow** for scalable and reliable biodiversity monitoring:
1. **PAM (Passive Acoustic Monitoring):** Collection of long-term audio data.
2. **Species Identification:** Convolutional neural network (CNN)-based species classification using the out-of-the-box BirdNET V2.4 model; expert annotations serve as reference data (ground truth).
3. **Calculation of Multidimensional Diversity Metrics:** Estimation of (alpha and) beta diversity across three dimensions: taxonomic, functional, and phylogenetic, using Hill numbers.
4. **Performance Benchmarking and Validation:** Quantifying the reliability of the AI-derived metrics and informing the selection of optimal model- and metric-specific parameters

## Key Findings
* CNN-derived **beta diversity** estimates performed **exceptionally well**, with taxonomic turnover showing the strongest agreement **(R² = 0.92)**.
* CNN-derived **alpha diversity** correlated **poorly** with expert assessments.
* The out-of-the-box BirNET V2.4 - without species-specific thresholds and regional retraining - captures beta diversity well.
* The acoustically complex, hyperdiverse tropical Chocó Forest in Ecuador served as a **rigorous "Proof of Concept"** and **supports the transferability** to less species-rich regions with more comprehensive training data.
