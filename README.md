# Intrusion-Detection-System
Group Project for CMPT 318 - Special Topics in Computing Science: Cybersecurity

This project analyzes household energy consumption data using Principal Component Analysis (PCA) and Hidden Markov Models (HMM). The goal is to reduce dimensionality, model temporal patterns, and detect anomalies based on deviations in log-likelihood.


## Table of Contents
1. [Navigation Guide](#1-navigation-guide)
2. [Installation](#install)
3. [Getting Started](#start)
4. [Features](#features)



<a name="navigation"></a>

## 1. Navigation Guide

```bash
repository
├── Documents/          ## Reports
├── TermProject.r       ## code
├── TermProjectData.txt ## data
```



<a name="install"></a>

## 2. Installation

This project requires using R and the following R libraries are used:
- depmixS4
- dplyr
- ggbiplot
- ggplot2
- lubridate
- patchwork
- readr
- tidyr

You can install the required libraries using the following command:
```bash
install.packages(c("depmixS4","dplyr","ggplot2","lubridate","patchwork","readr","tidyr"))
```


<a name="start"></a>

## 3. Getting Started

Follow the instructions to run the main script _main.py_:

#### 3.1. Clone and Navigate
```bash
# 1. Clone this repo to your local machine
git clone $THISREPO
# 2. Navigate into the repository directory
cd $THISREPO
```

#### 3.2. Start
1. Open Term _TermProject.r_ file
2. Curser click on any position of the code
3. press Ctrl+A to select all
4. press Ctrl+Enter to run

This generates all the plots shown in report.




<a name="features"></a>

## 4. Features
Data Processing:
- Missing values are removed.
- Date and time are combined into a single timestamp.
- Dataset is split into:
    - Training set: years ≤ 2008
    - Testing set: year = 2009
- All numeric features are standardized using training mean and standard deviation.


Dimensionality Reduction (PCA):
1. Number of principal components is selected based on the number of component that ≥ 80% cumulative variance explained.
2. Feature importance is calculated using Absolute loadings and weight loading.
3. Top features selected based on highest total weighted loading. 


Hidden Markov Model (HMM):
1. Implemented using Gaussian emission distributions and multiple observed variables.
2. Models are trained from 4 to 20 hidden states.
3. Each model computes both training and testing log-likelyhood.


Anomaly Detection:
1. Best number of states is selected based on the highest test performace and low train test gap.
2. Test data is split into dequential partitions and each computes the log-likelyhood using teh trained model.