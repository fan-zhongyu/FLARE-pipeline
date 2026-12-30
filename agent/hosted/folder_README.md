# FLARE tools, read only

This folder is everything a container host needs to build and run a server
that lets a chat client read the tables of published FLARE analyses.

FLARE is a factor analysis of GWAS summary statistics across many traits: it
finds groups of traits that share genetic variants, and gives every variant
a score and every trait a loading on each group (a factor). With this server
a question such as "which traits load on the factor that holds LDL
cholesterol?" is answered from the numbers of record and not from memory.

## What is in the folder

| Path | What it is |
| --- | --- |
| `Dockerfile` | the image: R with three packages, Python, and the two folders below |
| `pipeline/` | the part of the FLARE pipeline the server needs |
| `atlas/` | per published analysis its manifest, its status, its run specification and its tables |
| `CONTENTS.txt` | the version of the pipeline, the analyses, and every file with its size and SHA-256 |

Nothing is fetched while the image is built except the packages of the
distribution, and the container needs no key, no account and no outgoing
connection.

## The server

It speaks the Model Context Protocol over HTTP on port 8080, at the path
`/mcp`. A host that puts HTTPS in front of the container gives it its public
address; a chat client adds that address, followed by `/mcp`, as a remote
MCP server (some clients call this a custom connector).

Three tools, all of which only read:

| Tool | What it does |
| --- | --- |
| `list_fits` | lists the published analyses |
| `get_table` | reads rows of one table of an analysis: traits, loadings, factors, variant scores, top loci, enrichment and others |
| `search_catalogue` | searches a catalogue of GWAS summary statistics of public biobanks by trait, ancestry and sample size |

Two prompts (`instructions`, the rules the assistant is asked to keep, and
`explore_published_analysis`, a short way through an analysis) and a few
small resources (the catalogue, and per analysis its manifest and its table
of factors).

It runs nothing: no new analysis, no projection of a trait, no upload. Those
need the pipeline on one's own machine, which has all fourteen tools.
Nothing a visitor sends is stored. The log has one line per request with the
time and the name of the tool, and neither the visitor's address nor what
was asked for.

Treat what an assistant says about these tables as a reading aid. The
numbers of record are the tables themselves.

## Where it comes from

The pipeline, with the code of this server and how to deploy it
(`agent/hosted/`): <https://github.com/fan-zhongyu/FLARE-pipeline>.
