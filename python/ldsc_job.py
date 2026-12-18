#!/usr/bin/env python
"""LD score regression for the pipeline, with the pinned LDSC code called in-process.

Usage: ldsc_job.py <job.json>

The job description is written by stages 2 (ldsc) and 5 (covariance):
  ldsc_home    directory that holds ldsc.py and the package ldscore
  ref_ld_chr   prefix of the LD score files, one file per chromosome
  w_ld_chr     prefix of the regression weight files
  n_blocks     number of jackknife blocks
  two_step     cut-off of the two-step estimator in the pairwise regressions
  traits       list of {id, sumstats, prevalence}; sumstats is a file with the
               columns SNP, A1, A2, N, Z; prevalence is the share of cases of a
               binary trait and null for a quantitative trait
  tasks        any of "h2" and "pairs"
  exclude      file with one variant per line that is left out of every
               regression (the variants of the factorization panel), or null
  threads      number of worker processes
  out          directory for the results

Results:
  out/h2.tsv     one row per trait: heritability on the observed scale, on the
                 liability scale for a binary trait (population prevalence set
                 to the sample prevalence), intercept, mean chi-square
  out/pairs.tsv  one row per pair: genetic correlation and the intercept of the
                 genetic covariance regression with their jackknife standard
                 errors
  out/logs/      what LDSC writes while it runs

A trait or a pair whose regression fails gets a row that says so, and the
program still ends with code 0: one failed estimate is something the pipeline
reports, not a reason to lose the others. A non-zero code means that the job
itself could not be run.

The regressions are the ones of the earlier panels: univariate LDSC with 200
blocks; for the pairs one anchor trait at a time against all later traits, the
LD scores and the anchor read once, both intercepts free.
"""
import csv
import json
import math
import os
import re
import sys
import traceback
from multiprocessing import Pool

JOB = {}
EXCLUDE = frozenset()
MODULES = {}

H2_COLUMNS = ['trait', 'status', 'h2_observed', 'h2_observed_se', 'h2_liability', 'h2_liability_se',
              'intercept', 'intercept_se', 'mean_chisq', 'lambda_gc', 'ratio', 'ratio_se', 'snps', 'error']
PAIR_COLUMNS = ['trait_1', 'trait_2', 'status', 'rg', 'rg_se', 'rg_status', 'intercept', 'intercept_se',
                'snps', 'error']


class Log(object):
    """The log object LDSC writes to; keeps the count of SNPs of the last merge."""

    def __init__(self, path):
        directory = os.path.dirname(path)
        if not os.path.isdir(directory):
            os.makedirs(directory, exist_ok=True)
        self.handle = open(path, 'w')
        self.snps = None

    def log(self, text):
        text = str(text)
        found = re.findall(r'(\d+) SNPs remain', text)
        if found:
            self.snps = int(found[-1])
        self.handle.write(text + '\n')
        self.handle.flush()

    def close(self):
        self.handle.close()


def number(value):
    """A finite float, or None."""
    try:
        value = float(value)
    except (TypeError, ValueError):
        return None
    return value if math.isfinite(value) else None


def modules():
    """The pinned LDSC code, imported once per process and with its readers adjusted."""
    if MODULES:
        return MODULES['ldsc'], MODULES['ss'], MODULES['reg']
    sys.path.insert(0, JOB['ldsc_home'])
    import ldsc
    from ldscore import sumstats as ss
    from ldscore import regressions as reg

    # Summary statistics are read without the excluded variants. They are not
    # kept in memory between regressions: with 120 traits a store of every
    # file per worker took tens of gigabytes.
    read_sumstats = ss._read_sumstats

    def read(args, log, fh, alleles=False, dropna=False):
        table = read_sumstats(args, log, fh, alleles=alleles, dropna=False)
        if EXCLUDE:
            table = table[~table.SNP.isin(EXCLUDE)].reset_index(drop=True)
        return table.dropna(how='any') if dropna else table

    ss._read_sumstats = read

    # LD scores and weights are the same for every regression of a job; each
    # worker reads them once.
    def once(original):
        store = {}

        def cached(args, log):
            if 'data' not in store:
                store['data'] = original(args, log)
            return store['data'].copy()

        return cached

    ss._read_ref_ld = once(ss._read_ref_ld)
    ss._read_w_ld = once(ss._read_w_ld)
    MODULES.update(ldsc=ldsc, ss=ss, reg=reg)
    return ldsc, ss, reg


def last_lines(text, limit=600):
    return ' | '.join(line.strip() for line in text.strip().splitlines())[-limit:]


def run_h2(trait):
    ldsc, ss, reg = modules()
    prefix = os.path.join(JOB['out'], 'logs', 'h2_' + trait['id'])
    record = dict.fromkeys(H2_COLUMNS)
    record.update(trait=trait['id'], status='failed')
    log = Log(prefix + '.log')
    try:
        argv = ['--h2', trait['sumstats'], '--ref-ld-chr', JOB['ref_ld_chr'], '--w-ld-chr', JOB['w_ld_chr'],
                '--n-blocks', str(JOB['n_blocks']), '--out', prefix]
        prevalence = trait.get('prevalence')
        if prevalence is not None:
            argv += ['--samp-prev', '%.6g' % prevalence, '--pop-prev', '%.6g' % prevalence]
        fit = ss.estimate_h2(ldsc.parser.parse_args(argv), log)
        record.update(h2_observed=number(fit.tot), h2_observed_se=number(fit.tot_se),
                      intercept=number(fit.intercept), intercept_se=number(fit.intercept_se),
                      mean_chisq=number(fit.mean_chisq), lambda_gc=number(fit.lambda_gc),
                      ratio=number(fit.ratio), ratio_se=number(fit.ratio_se), snps=log.snps)
        if prevalence is not None and record['h2_observed'] is not None:
            scale = float(reg.h2_obs_to_liab(1.0, float('%.6g' % prevalence), float('%.6g' % prevalence)))
            record['h2_liability'] = number(scale * record['h2_observed'])
            record['h2_liability_se'] = number(scale * record['h2_observed_se']) if record['h2_observed_se'] is not None else None
        estimated = record['h2_observed'] is not None and record['h2_observed_se'] is not None
        record['status'] = 'ok' if estimated else 'not_finite'
    except Exception:
        record['error'] = last_lines(traceback.format_exc())
    log.close()
    return record


def pair_record(fit, snps):
    record = dict(rg=number(fit.rg_ratio), rg_se=number(fit.rg_se), intercept=number(fit.gencov.intercept),
                  intercept_se=number(fit.gencov.intercept_se), snps=int(snps))
    estimated = record['intercept'] is not None and record['intercept_se'] is not None
    record['status'] = 'ok' if estimated else 'not_finite'
    # A genetic correlation is not defined when a heritability estimate is
    # negative, and one far outside [-1, 1] is noise; both are told apart
    # from an estimate.
    if getattr(fit, '_negative_hsq', False):
        record['rg_status'] = 'negative_h2'
    elif record['rg'] is None or record['rg_se'] is None:
        record['rg_status'] = 'not_finite'
    elif abs(record['rg']) > 1.2:
        record['rg_status'] = 'out_of_bounds'
    else:
        record['rg_status'] = 'ok'
    if record['rg_status'] in ('negative_h2', 'not_finite'):
        record['rg'] = record['rg_se'] = None
    return record


def run_anchor(index):
    """All pairs of trait `index` with the traits after it."""
    ldsc, ss, reg = modules()
    traits = JOB['traits']
    anchor = traits[index]
    others = traits[index + 1:]
    prefix = os.path.join(JOB['out'], 'logs', 'pairs_' + anchor['id'])
    log = Log(prefix + '.log')
    records = []

    def failed(text):
        rows = []
        for other in others[len(records):]:
            row = dict.fromkeys(PAIR_COLUMNS)
            row.update(trait_1=anchor['id'], trait_2=other['id'], status='failed', rg_status='failed', error=text)
            rows.append(row)
        return rows

    try:
        files = [anchor['sumstats']] + [other['sumstats'] for other in others]
        argv = ['--rg', ','.join(files), '--ref-ld-chr', JOB['ref_ld_chr'], '--w-ld-chr', JOB['w_ld_chr'],
                '--two-step', str(JOB['two_step']), '--n-blocks', str(JOB['n_blocks']), '--out', prefix]
        args = ldsc.parser.parse_args(argv)
        count = len(files)
        args.intercept_h2 = [None] * count
        args.intercept_gencov = [None] * count
        args.samp_prev = [None] * count
        args.pop_prev = [None] * count
        M, weight, columns, first, _ = ss._read_ld_sumstats(args, log, anchor['sumstats'], alleles=True, dropna=True)
    except Exception:
        log.close()
        return failed(last_lines(traceback.format_exc()))
    for k, other in enumerate(others):
        row = dict.fromkeys(PAIR_COLUMNS)
        row.update(trait_1=anchor['id'], trait_2=other['id'], status='failed', rg_status='failed')
        try:
            merged = ss._read_other_sumstats(args, log, other['sumstats'], first, columns)
            row.update(pair_record(ss._rg(merged, args, log, M, columns, weight, k), len(merged)))
        except Exception:
            row['error'] = last_lines(traceback.format_exc())
        records.append(row)
    log.close()
    return records


def start(job, exclude):
    global JOB, EXCLUDE
    JOB = job
    EXCLUDE = exclude


def write_table(path, columns, rows):
    def cell(value):
        if value is None:
            return 'NA'
        if isinstance(value, float):
            return '%.17g' % value
        return str(value).replace('\t', ' ').replace('\n', ' ')

    with open(path, 'w', newline='') as handle:
        writer = csv.writer(handle, delimiter='\t', lineterminator='\n', quoting=csv.QUOTE_NONE, quotechar=None, escapechar='\\')
        writer.writerow(columns)
        for row in rows:
            writer.writerow([cell(row.get(name)) for name in columns])


def main(argv):
    if len(argv) != 2:
        sys.stderr.write(__doc__)
        return 2
    with open(argv[1]) as handle:
        job = json.load(handle)
    exclude = frozenset()
    if job.get('exclude'):
        with open(job['exclude']) as handle:
            exclude = frozenset(line.strip() for line in handle if line.strip())
    os.makedirs(os.path.join(job['out'], 'logs'), exist_ok=True)
    traits = job['traits']
    threads = max(1, int(job.get('threads') or 1))
    start(job, exclude)

    def each(function, items):
        items = list(items)
        if threads == 1 or len(items) < 2:
            return [function(item) for item in items]
        with Pool(min(threads, len(items)), initializer=start, initargs=(job, exclude)) as pool:
            return pool.map(function, items, chunksize=1)

    if 'h2' in job['tasks']:
        write_table(os.path.join(job['out'], 'h2.tsv'), H2_COLUMNS, each(run_h2, traits))
    if 'pairs' in job['tasks']:
        rows = [row for part in each(run_anchor, range(len(traits) - 1)) for row in part]
        write_table(os.path.join(job['out'], 'pairs.tsv'), PAIR_COLUMNS, rows)
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv))
