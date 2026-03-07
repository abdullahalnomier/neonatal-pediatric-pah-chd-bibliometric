library(bibliometrix)

# 1. Import the three databases (make sure to run these lines first)
wos_data <- convert2df("D:/Research02/all-file/wos_download.txt.txt", dbsource = "wos", format = "plaintext")
scopus_data <- convert2df("D:/Research02/all-file/scopus_download.bib", dbsource = "scopus", format = "bibtex")
pubmed_data <- convert2df("D:/Research02/all-file/pubmed_download.txt.txt", dbsource = "pubmed", format = "pubmed")

# 2. The magic solution: Use mergeDbSources instead of rbind
# This function will unify columns and automatically remove duplicates
final_dataset <- mergeDbSources(wos_data, scopus_data, pubmed_data, remove.duplicated = TRUE)

# 3. Save the final file
write.csv(final_dataset, "D:/Research02/all-file/Triple_Merged_Success.csv", row.names = FALSE)

# 4. Run the analysis
biblioshiny()

# Run the interface with the merged data loaded directly
biblioshiny(M = final_dataset)

# Run the interface with the merged data input directly
biblioshiny(M = final_dataset)