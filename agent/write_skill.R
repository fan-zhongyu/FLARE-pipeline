# Write the skill of the plugin from the texts it is made of:
#
#   Rscript agent/write_skill.R
#
# The skill (agent/plugin/skills/<name>/SKILL.md) is the instruction text of
# tests/agent/instructions.md, word for word, followed by the workflows of
# agent/workflows. It is a copy: change those files and run this again. The
# unit tests fail when the copy is not what agent_skill_text() gives.
local({
  file_argument <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  home <- dirname(dirname(normalizePath(sub("^--file=", "", file_argument[[1L]]))))
  source(file.path(home, "R", "load.R"))
  load_pipeline(home)
  target <- file.path(home, "agent", "plugin", "skills", SKILL_NAME, "SKILL.md")
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  writeBin(charToRaw(agent_skill_text(home)), target)
  cat("written: ", target, " (", file.size(target), " bytes)\n", sep = "")
})
