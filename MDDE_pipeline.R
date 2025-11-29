library(flowCore) # For basic data manipulation
library(openCyto) # For gating functions
library(ggcyto) # For visualization

# First, we will load the gates previously defined by me
load("MMB_gate.Rdata") # use whichever path brings you to this file.
load("Complex_gate.Rdata") # use whichever path brings you to this file.

Experiment_flowSet = read.flowSet(path="FILE_PATH") # Load in a folder of .fcs files as a 'flowSet'. 
# Think of this as a list of flowframes, which are files containing the data about a specific reading.

# Log transform the data
log1p_Experiment_flowSet = transform(Experiment_flowSet[],
                           `FL1-H` = log1p(`FL1-H`),
                           `SSC-H` = log1p(`SSC-H`),
                           `FSC-H` = log1p(`FSC-H`))

# Create a gate structure around the flowframes.
gs_Experiment <- flowWorkspace::GatingSet(log1p_Experiment_flowSet)

# Create a system of visualization. To look at this, uncomment the viz command.
viz <- ggcyto(
  gs_Experiment,
  subset = "root",
  aes(x = "FL1-H",y='FSC-H')
) +
  geom_hex(bins=256)+
  facet_wrap(~name)

#viz

# Remove debris from the flowframes for further analysis.
gs_add_gating_method(
  gs_Experiment,
  alias = "nonDebris",
  pop = "+",
  parent = "root",
  dims = "FSC-H",
  gating_method = "boundary",
  gating_args = list(
    min = 13.3,
    max=14
  )
)

recompute(gs_Experiment) # This "officially" adds the gates

# Adding pre-defined gates (note, these are defined in another file and will not work without being pre-defined).
# MMBs = magnetic microbeads, Complex = bound magnetic microbeads and fluorescent polystyrene beads.
gs_pop_add(gs_Experiment, gate_mmb_one, parent = "nonDebris", name = "MMBs")
gs_pop_add(gs_Experiment,rg,parent="nonDebris",name="Complex")

recompute(gs_Experiment) # Officially adding more gates

# Visualizing the gates altogether
viz +
  geom_gate(gs_pop_get_gate(gs_Experiment, "Complex"), colour = "red") +
  geom_gate(gs_pop_get_gate(gs_Experiment, "MMBs"), colour = "red") +
  geom_stats(
    type = "percent",
    adjust=02)

# Extracting the number of events in each gate.
stats_table_Experiment <- gs_pop_get_stats(gs_Experiment)

# Exporting the .csv file for further analysis, graphical representations, and statistics.
write.csv(stats_table_Experiment,"stats_table_Experiment.csv")