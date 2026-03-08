## Projet:Metanalyse Mpox Vaccination in Africa
## Updated : 08/03/2025
## Auteur: Dr Cheuyem Fabrice Zobel


## Packages ----------------------------------------------------------------

pacman::p_load(meta,
               metafor)


## Import database ------------------------------

library(readxl)
meta <- read_excel("data_base.xlsx")
View(meta)

## Meta_analysis -----------------------------------------------------------

### Vaccination uptake -----------------------------

#### Pooled proportion-------------------------

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      data = meta,
                      method = "GLMM",
                      sm = "PLOGIT",
                      pscale=100)
forest(meta_pooled,
       common = FALSE,
       random = TRUE,
       digits=2,
       squaresize=0.5,
       col.diamond.common ="black",
       col.diamond.random="black",
       colgap.left = "2mm",
       prediction = FALSE,
       leftcols = c("studlab", "study_year", "country"),
       leftlabs = c("Study", "Study year", "Country"),  
       xlim = c(0, 60))

#### Subgroup analysis acceptance -----------------------------------------------

colnames(meta)

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (study_year),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)


meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (country),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (participant),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (design),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (sampling),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (sampling),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (sample_size_group),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (country_region_1),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (country_region_2),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (setting),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

# Generate the forest plot
forest(meta_pooled,
       common = FALSE,
       random = TRUE,
       digits=2,
       squaresize=0.5,
       col.diamond.common ="black",
       col.diamond.random="black",
       colgap.left = "2mm",
       prediction = FALSE,
       xlim = c(0, 100))



#### Publication bias_funnel plot -----------------------------

colnames(meta)

meta_funnel<-metaprop(event = vaccine_uptake,
                      n = sample_size,
                      data = meta)
meta_funnel

funnel(meta_funnel,
       
       xlab="Log (Vaccine uptake rate)",
       ylab="Standard error")

# Generate the forest plot
funnel (meta_funnel,
        xlab="Logit transformed proportion of vaccine uptake",
        ylab="Standard error"
)

#### Sensitivity test -----------------------------------------

forest(metainf(meta_pooled),
       common = FALSE,
       random = TRUE,
       digits=2,
       squaresize=0.5,
       col.diamond.common ="black",
       col.diamond.random="black",
       colgap.left = "2mm",
       prediction = FALSE,
       pscale = 100,
       xlim = c(0, 50))

#### Perform Egger's test --------------------------------------------

colnames(meta)

meta_funnel <- metaprop(event = vaccine_uptake,
                        n = sample_size,
                        data = meta)


Egger_test <- metabias(meta_funnel,
                       method = "egger",
                       proportion = TRUE)

# Print the results
print(Egger_test)

#### Perform Begg's test --------------------------------------------

meta_funnel <- metaprop(event = vaccine_uptake,
                        n = sample_size,
                        data = meta)


Begg_test <- metabias(meta_funnel,
                      method = "begg",
                      proportion = TRUE)

# Print the results
print(Begg_test)


## Trim-and-fill method --------------------------------------------------------

# Apply the trim-and-fill method
res_tf <- trimfill(meta_pooled)

# Print the results
summary(res_tf)


forest (res_tf,
        xlim = c(0, 100))


### Vaccination acceptance -----------------------------

#### Pooled proportion-------------------------

library(readxl)
meta <- read_excel("vaccine_acceptance.xlsx")
View(meta)

colnames(meta)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      data = meta,
                      method = "GLMM",
                      sm = "PLOGIT",
                      pscale=100)
print (meta_pooled)

forest(meta_pooled,
       common = FALSE,
       random = TRUE,
       digits=2,
       squaresize=0.5,
       col.diamond.common ="black",
       col.diamond.random="black",
       colgap.left = "2mm",
       prediction = FALSE,
       leftcols = c("studlab", "study_year", "country"),  # Columns to show on left
       leftlabs = c("Study", "Study year", "Country"),  # Custom headers
       xlim = c(0, 100))


#### Subgroup analysis acceptance -----------------------------------------------

## Use PFT is sample sizes are small or PRAW if sample size are large

colnames(meta)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (study_year),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)


meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (country),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (participant),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (design),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (sampling),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (sample_size_group),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (country_region_1),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (country_region_2),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)

meta_pooled<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      studlab = author,
                      subgroup = paste (setting),
                      data=meta,
                      method="GLMM",
                      sm="PLOGIT",
                      pscale=100)
print (meta_pooled)

# Generate the forest plot
forest(meta_pooled,
       common = FALSE,
       random = TRUE,
       digits=2,
       squaresize=0.5,
       col.diamond.common ="black",
       col.diamond.random="black",
       colgap.left = "15mm",
       prediction = FALSE,
       xlim = c(0, 100))


#### Publication bias_funnel plot -----------------------------

colnames(meta)

meta_funnel<-metaprop(event = vaccine_acceptance,
                      n = sample_size,
                      data = meta)
meta_funnel

funnel(meta_funnel,
       
       xlab="Log (Vaccine acceptance rate)",
       ylab="Standard error")

# Generate the forest plot
funnel (meta_funnel,
        xlab="Logit transformed proportion of vaccine acceptance",
        ylab="Standard error"
)


#### Sensitivity test -----------------------------------------

forest(metainf(meta_pooled),
       common = FALSE,
       random = TRUE,
       digits=2,
       squaresize=0.5,
       col.diamond.common ="black",
       col.diamond.random="black",
       colgap.left = "2mm",
       prediction = FALSE,
       pscale = 100,
       xlim = c(40, 60))

#### Perform Egger's test --------------------------------------------

colnames(meta)

meta_funnel <- metaprop(event = vaccine_acceptance,
                        n = sample_size,
                        data = meta)


Egger_test <- metabias(meta_funnel,
                       method = "egger",
                       proportion = TRUE)

# Print the results
print(Egger_test)

#### Perform Begg's test --------------------------------------------

meta_funnel <- metaprop(event = vaccine_acceptance,
                        n = sample_size,
                        data = meta)


Begg_test <- metabias(meta_funnel,
                       method = "begg",
                       proportion = TRUE)

# Print the results
print(Begg_test)


