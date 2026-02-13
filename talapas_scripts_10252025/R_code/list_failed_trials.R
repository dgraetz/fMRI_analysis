files <- list.files("/gpfs/projects/kuhl_lab/dgrtz/glacier/BIDS_files/derivatives/glm", pattern = "all_good", recursive = TRUE)
subs <- sub("sub-GLACIER([0-9]+).*", "\\1", files)
subs <- unique(subs)

for (subject in subs){

    relevant_files <- files[grepl(paste0("GLACIER", subject, "/"), files)]
    run_numbers <- sub(".*all_goodtr_([0-9]+)_.*", "\\1", relevant_files)
    trial_names <- sub(".*all_goodtr_[0-9]+_(.*)\\.1D", "\\1", relevant_files)
    
    df <- data.frame(subject = rep(subject, length(run_numbers)),
                    run = run_numbers,
                    trial = trial_names)

    write.csv(df, paste0("/gpfs/projects/kuhl_lab/dgrtz/glacier/BIDS_files/derivatives/csv/sub-GLACIER", subject, "/sub-GLACIER", subject, "_donotuse.csv"), row.names = FALSE)
}