# Worker tiers in a sourced file, as haemProcessR's _targets_tiers.R defines
# them: custom controllers in the controller group, each bound to an R variable
# whose name differs from the controller's. Built with crew.cluster directly
# (which is what hprcc::add_controller() does) so this works off-cluster.
tier <- function(name, cpus, mem_gb, minutes) {
    crew.cluster::crew_controller_slurm(
        name = name,
        workers = 1L,
        options_cluster = crew.cluster::crew_options_slurm(
            cpus_per_task = cpus,
            memory_gigabytes_required = mem_gb,
            time_minutes = minutes,
            partition = "compute"
        )
    )
}
targets::tar_option_set(controller = crew::crew_controller_group(
    tier("tiny", 2, 8, 60),
    tier("small_interim", 2, 20, 120),
    tier("medium_interim", 4, 40, 120),
    tier("object", 2, 120, 90),
    tier("large_mem_2x_interim", 8, 250, 240),
    tier("large_mem_3x", 8, 550, 720)
))
res <- function(name) {
    targets::tar_resources(crew = targets::tar_resources_crew(controller = name))
}
small <- res("small_interim")
medium <- res("medium_interim")
object <- res("object")
big <- res("large_mem_2x_interim")
