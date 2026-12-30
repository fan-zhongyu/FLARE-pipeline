# Workflow: run a new analysis from summary statistics

For a user who has GWAS summary statistics of several traits in one ancestry
group, or wants to choose them from the catalogue, and wants factors from
them. The run is made in four parts. Each part ends with something the user
decides, and the next part begins when the user asks for it.

Part 1: the traits and the files.

1. Find out the question, the ancestry group and which files the user has.
2. Without files: look traits up with `search_catalogue`, show the
   candidates and let the user settle on a list. Call the tool once more
   with the `ids` of that list and pass on the addresses and what has to be
   done with each file. The user fetches the files and puts them into
   `files/`. This part ends here until they are there.
3. With the files in `files/`: call `inspect_file` on each of them. Show
   which column was taken for what and which genome build the positions
   fit, and ask where the tool was not sure.

Part 2: the run specification and the traits.

4. Write the run specification, with the graph type, and show it in full.
   Wait for the user to confirm it.
5. Call `check_inputs` with the text that was confirmed, then
   `select_traits`. Show the trait table and explain every trait that was
   dropped or flagged. A trait the user wants in or out goes into the
   specification, which is shown and confirmed again.

Part 3: the panel, the graph and the fit, when the user asks for the fit.

6. Call `build_panel`, then `get_graph`, then `fit`. Say which graph was
   built and what its coverage on the panel is.
7. A long step can come back as running, or as a script the user has to
   start. Say which, and ask for the state with `get_status` when the user
   asks.
8. When the fit did not converge, stop here and do what the instructions say
   for a fit that did not converge.

Part 4: the validation and the report, each when the user asks for it.

9. `validate_factors`: say how many factors passed the screen, and describe
   only those.
10. `make_report`: say where the report is and where the graph check, the
    convergence record, the software versions and the run specification are.

A question of the pipeline, at any step, goes to the user as it is, and the
run waits for the answer; `answer_question` records the answer the user gave.
The finished run is read like a published analysis, under the name
`run/<name>`.
