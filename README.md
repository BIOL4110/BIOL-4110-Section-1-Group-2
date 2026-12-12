# BIOL-4110-Section-1-Group-2

Names of group members: Joe Lazarou, Madeleine McCormick, Gillian Payne, Maija Ranta, Jennifer Wilkins

This project examines the effect of climatic variables on flowering phenology at the Rocky Mountain Biological Laboratory (RMBL) in Colorado, USA, from 1975 to 2012. 

To address a research gap in the effect of climatic variables on the phenology of subalpine flowering plants at the RMBL, and on the phenology of late-flowering species in general, we examined which climatic variables were the strongest predictors of date of first flowering (DOFF) for early-flowering (EF) and late-flowering (LF) species. We analyzed 20 subalpine plant species, including 10 EF and 10 LF species. Linear mixed-effects models were used to examine relationships between DOFF and snowmelt day of year, mean spring temperature, mean summer temperature, and total summer precipitation. Our results reveal the importance of the examined climatic variables in shaping flowering phenology and the differences in climatic responses between flowering groups.

Flowering phenology data was collected by Dr. David W. Inouye and collaborators at the Rocky Mountain Biological Laboratory. Data was accessed through the University of Maryland's [digital repository](https://drum.lib.umd.edu/items/73ecb123-53df-4d9d-8779-e68cb7f6580d), where is it available for download. It is also archived on the [Open Science Framework](https://osf.io/jt4n5/), where the metadata is also available. No specific license was stated for the data. The data is publically available and can be used for teaching and research purposes. A full description of the data use policy can be found [here](https://osf.io/hy59v/wiki?wiki=4ebzt).

Climate data at the RMBL was obtained from 1)NOAA - Crested Butte Weather Station USC00051959 and 2) data collected by Billy Barr. The dataset used in this study was created by Rebecca Prather and collaborators and is associated with the data paper “Climate data from the Rocky Mountain Biological Laboratory (1975-2022)”. It is available to download through the [Open Science Framework](https://osf.io/8ezka/files/bgxr9). Data is under a CC-By Attribution 4.0 International license.

All data analysis was conducted in R using RStudio. Required packages are: tidyverse, ggplot2, MuMIn, lme4, lmerTest, visreg (version 3.0.0), patchwork, broom.mixed, and here. Package versions used in the analysis can be found in the documents folder in the [Session_Info](https://github.com/BIOL4110/BIOL-4110-Section-1-Group-2/blob/main/documents/Session_Info.txt) file. 

R scripts should be run in the following order: 1_Download_and_Clean_Data, 2_Statistical_Analysis, 3_Results_and_Figures.

Our final report can be found [here](https://github.com/BIOL4110/BIOL-4110-Section-1-Group-2/blob/main/documents/BIOL%204110%20Group%20Project%20-%20Final%20Report.pdf).

Here is the link to our [team agreement](https://github.com/BIOL4110/BIOL-4110-Section-1-Group-2/blob/main/team_agreement.md).