# Workflow: project a trait onto a fit

For a user who has the summary statistics of one more trait and wants to
know where it falls on the factors of a fit that is already there. The fit
stays as it is; nothing of it is run again.

1. The fit: when the user has not named it, call `list_fits` and ask which.
   The trait has to be of the ancestry group of the fit; say which group the
   fit is of.
2. The file is in `files/` of the session. Call `project_trait` with the fit
   and the file straight away. The projection reads the columns, the genome
   build and the alleles itself, so the file is not inspected first and the
   user is not asked about them beforehand.
3. When the return has `"state": "question"`, put each question to the user
   with the options the tool gives, and stop. After the answer, call
   `project_trait` again with the same fit and file and the user's answers
   as `answers`.
4. The projection can end without a result: the file looks like another
   ancestry group than the fit, or it holds too few of the variants of the
   fit. Say what the return says. Nothing gets around these two checks.
5. When the return has the result, report it as it stands:
   - whether the trait falls on the factors, and what the return says this
     rests on;
   - the loadings, largest in absolute value first, each with the measures
     of stability the tool gives for it;
   - the traits of the fit it resembles most;
   - the extra variance estimated for the trait.
   Work nothing out from these numbers: no differences, no sums, no shares
   of your own.
6. When the trait does not fall on the factors, say so plainly. Its loadings
   are then not read as a description of the trait.
7. Describe a factor the trait loads on from the table `factors` of the fit,
   and only when the factor passed the screen.
