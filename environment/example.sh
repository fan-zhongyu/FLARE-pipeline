# Settings of the FLARE pipeline for one machine. Copy this file, fill in
# the paths, and source the copy:
#
#   source environment/my-machine.sh
#
# Every line may be left out when its default fits; environment/README.md
# has the list. Lines that are commented out here show the form of a value.

# R. Without these, `Rscript` on the PATH and its default libraries are used.
# export FLARE_RUN_RSCRIPT=/path/to/R/bin/Rscript
# export FLARE_RUN_RLIB=/path/to/an/R/library/with/FLARE

# The reference data packages: one sub-directory per ancestry (EUR, EAS),
# each with its reference.json. See runs/reference/README.md.
export FLARE_RUN_REFERENCE=/path/to/reference

# Only for a run that starts from summary statistics files (stages 2, 4, 5):
# LD score regression (the Python 3 port, at the commit environment/README.md
# names) with the Python it runs in, and PLINK 2.
# export FLARE_RUN_LDSC_PYTHON=/path/to/python
# export FLARE_RUN_LDSC_HOME=/path/to/ldsc
# export FLARE_RUN_PLINK2=/path/to/plink2

# Only for flare-chat: the Python that has the library of the model provider.
# The API key is not set in a file. agent/README.md says how to type it into
# the terminal when it is needed.
# export FLARE_AGENT_PYTHON=$HOME/.venvs/flare-agent/bin/python
