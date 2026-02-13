library(tidyverse)
subjects <- str_extract(data_files, "(?=sub-)[[:print:]]*(?=/sub)")
subjects <- subjects[!grepl("14", subjects)]
subject_no <- str_extract(subjects, "[[:digit:]]+")
subject_no <- as.numeric(subject_no)

uneven <- subjects[subject_no %% 2 == 1]
even <-  subjects[subject_no %% 2 == 0]

set.seed(2024)
new_even <- sample(even, length(uneven), replace = FALSE) %>% sort()

all_subjects <- c(uneven, new_even) %>% sort()
write.csv(all_subjects, "use_subjects.csv", row.names = FALSE)
