library(targets)
source("tiers.R")
# Targets that set no resources get the custom small tier.
tar_option_set(resources = small)
list(
    tar_target(seurat_merged_lean, 1, resources = big),
    tar_target(seurat_lean_path, 1, resources = object),
    tar_target(doublet_tbl, 1, resources = medium),
    tar_target(traditional_qc, 1),
    tar_target(metadata_path, "metadata.csv", deployment = "main")
)
