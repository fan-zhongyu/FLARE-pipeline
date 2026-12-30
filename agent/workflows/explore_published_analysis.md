# Workflow: explore a published analysis

For a user who wants to read a fit that is already there. No file of the
user is needed, and nothing is run.

1. Call `list_fits`. Say which fits can be read and what each of them is,
   as the return gives it: the cohort, the ancestry, the number of traits
   and of variants, the graph, the number of factors and how many of them
   passed the screen, and the versions of FLARE and of the pipeline. When
   the list is empty, say so and stop.
2. When the user has not said which fit and what they want to know, ask.
3. Read the table `factors` of the fit first. It says which factors passed
   the screen and what the label of each factor rests on.
4. Then read what the question needs:
   - the traits of a factor: the table `loadings`, sorted by the column of
     that factor, by absolute value, largest first;
   - the variants of a factor and their nearest genes: `top_loci`, with the
     factor as a key;
   - the gene sets of a factor: `enrichment`, with the factor as a key;
   - one trait: its row of `traits`, and its row of `loadings` for the
     factors it loads on.
5. A trait has the name the fit's own tables give it, which can differ from
   its identifier in the catalogue. Take the name from the table `traits`
   of the fit before using it as a key.
6. Ask for the rows of one factor per call. A call returns the first rows of
   the table that match, and `rows_matching` is the count over everything
   that matched; with two factors as keys, the rows returned can all belong
   to the first of them. When saying how many rows were read, count the rows
   that were returned.
7. In the reply, give every number with the fit and the table it came from,
   name the factors as the rules on naming factors say, and say what was not
   looked at.
