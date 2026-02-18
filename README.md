# Logistics Delivery Performance Analysis

This repository contains R code for the Operations Analytics Individual Assignment analyzing on-time delivery performance in a trucking and logistics company.

## Dataset
- 170,820 delivery events
- 54 variables (operational, driver, asset, route characteristics)
- Binary classification: on-time vs late delivery

## Files

### `logistics_analysis.R`
Data preparation and exploratory analysis (Sections 3-4 of report):
- Data integration from relational tables
- Missing value handling and feature engineering
- Exploratory data analysis with 4 key charts
- Exports: `modelling_dataset_final.csv` and EDA charts

### `logistics_modelling.R`
Model training and evaluation (Section 5 of report):
- Train/test split (80/20 stratified)
- Three models: Naive Baseline, Logistic Regression, KNN
- Performance evaluation: confusion matrices, ROC curves, AUC
- Exports: model comparison table, ROC curves, odds ratio plots

## How to Run

1. Place all CSV files in the same directory as the R scripts
2. Set working directory: `setwd("path/to/your/folder")`
3. Run `logistics_analysis.R` first (creates cleaned dataset)
4. Then run `logistics_modelling.R` (performs modeling)

## Requirements
```r
install.packages(c("tidyverse", "lubridate", "scales", "patchwork", 
                   "caret", "class", "pROC"))
```

## Results
- Best Model: Logistic Regression
- Performance: AUC = 0.614, Accuracy = 61.4%
- Key Predictors: Detention time, event type, origin/destination states

## Author
Yen Linh Tran  
Trinity College Dublin - Operations Analytics 2025/26
```

4. Click Commit changes

### Step 5: Copy the link
1. The repository URL will be: `https://github.com/your-username/logistics-delivery-analysis`
2. Copy this link → paste it into the report:
```
All R code is available at: 
https://github.com/your-username/logistics-delivery-analysis
```

---

## METHOD 2: Using GitHub Desktop (easier if you frequently update code)

### Step 1: Download GitHub Desktop
1. Go to https://desktop.github.com
2. Download → Install → Sign in with your GitHub account

### Step 2: Create a repository
1. Open GitHub Desktop
2. File → New Repository
   - Name: `logistics-delivery-analysis`
   - Local path: Select the folder containing your R file.
   - Initialize with README
3. Click Create Repository

### Step 3: Add files
1. Copy the two R files to the selected folder.
2. GitHub Desktop will automatically detect them and they will appear in the "Changes" tab.
3. Type the commit message: `Add R analysis and modeling scripts`.
4. Click "Commit to main".

### Step 4: Publish to GitHub
1. Click "Publish repository" (top corner)
2. Uncheck "Keep this code private"
3. Click "Publish repository"

### Step 5: Get the link
1. Click "View on GitHub" → copy the URL from your browser

---

## METHOD 3: Using RStudio (integrated)

### Step 1: Setting up Git in RStudio
1. Tools → Global Options → Git/SVN
2. Click "Enable version control"
3. Sign in GitHub account

### Step 2: Create Project
1. File → New Project → New Directory → New Project
2. Name: `logistics-delivery-analysis`
3. Tick "Create a git repository"

### Step 3: Add files & Commit
1. Copy 2 file R vào project folder
2. Open tab "Git" (góc trên bên phải RStudio)
3. Tick ​both files → Click "Commit"
4. Type message: `Initial commit - analysis scripts`
5. Click "Commit"

### Step 4: Push to GitHub
1. Click "Push" 
2. If prompted for remote access → select "Create on GitHub"
3. Select Public → OK

---

## PROPOSED FOLDER STRUCTURE
```
logistics-delivery-analysis/
│
├── README.md                        # Instructions for use
├── logistics_analysis.R             # Script part 3-4
├── logistics_modelling.R            # Script part 5
│
├── data/                            # (optional - if you want to share data)
│   └── README.md                    # "Data files not included due to size"
│
└── outputs/                         # (optional)
    ├── chart1_overall_ontime.png
    ├── chart5_roc_curves.png
    └── model_comparison_table.csv
```

**Note:** DO NOT upload the original CSV file (it's too large) — just the code.

---

## FINAL CHECKLIST:

Before submitting the link to the professor, please check:

- [ ] The repository is **Public** (not Private)
- [ ] There is a **README.md** file explaining how to run it
- [ ] There are **both R** files (analysis + modeling)
- [ ] The code has clear **comments**
- [ ] Test the link using **Incognito mode** (ensure the professor can see it)
- [ ] The link is pasted correctly into the report at the following line:
```
  All R code is available at: [PASTE LINK HERE]
```

---

## STANDARD SAMPLE LINK:
```
[https://github.com/yenlinhtran/logistics-delivery-analysis](https://github.com/trany-eng/logistics-delivery-analysis)
