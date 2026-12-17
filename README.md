
# glr: Graphical Literature Review

<!-- badges: start -->
<!-- badges: end -->

glr is a minimalist tool for giving structure to your literature review library.
You keep a BibTeX file of the papers in your review; glr links them to
[OpenAlex](https://openalex.org) and finds:

-- **sources**: the works your papers cite
-- **leading papers**: newer works that cite your papers

It tracks what you've read and draws everything as an interactive network,
so you can see where related papers are and help find what to read next.

## Installation

``` r
install.packages("pak")
pak::pkg_install("chrissobczak/glr")
```

## Get an OpenAlex API key

OpenAlex is free, but requests are limited without a key.

1. Create an account at <https://openalex.org/signup>
2. Create a key at <https://openalex.org/settings/api-key>
3. Add the key to your R startup file (`.Rprofile`) with:
```r
# Either manually open and edit the file or use:
usethis::edit_r_profile()
options(openalexR.apikey = "REPLACE_WITH_YOUR_KEY")
```

With the API key in your startup file, R will have access to the key
whenever you start R, and `openalexR` will use it automatically.

## Create a library

```r
library(glr)
lib <- glr_init("~/path/to/your/library")
```

This creates a folder with an empty `library.bib` (or starts a library from
a pre-existing file) and these subfolders:

| Folder | Contents |
|---|---|
| `pdfs/` | the paper in PDF format, named `<key>.pdf` |
| `supp/` | any supplemental files to the papers in subfolders named `<key>` |
| `notes/` | your notes, named `<key>.md` |
| `cache/` | OpenAlex data; glr rebuilds if it is deleted |

## Add papers to `library.bib`

Your library is exactly the entries in `library.bib`.
Paste in entries exported from Zotero, Google Scholar, a journal page
or `doi2bib` script and manually edit for accuracy.
Each needs a **key** and ideally a **DOI**:

```bibtex
@article{MacFadden_2026,
    title = {Impact of {Level} of {Guidance} on the {Accuracy} of {Static} {Computer‐Assisted} {Implant} {Surgery} {(s‐CAIS):} {An} {In} {Vitro} {Study}},
	author = {MacFadden, Eric C. and Sobczak, Chris M. and Guentsch, Arndt},
	journal = {Clinical Oral Implants Research},
	volume = {37},
	number = {11},
	pages = {1363--1374},
	year = {2026},
	month = sep,
	publisher = {Wiley},
	issn = {0905-7161},
	doi = {10.1111/clr.70179}
}
```

The key (`MacFadden_2026`) is the paper's **key** (ID) for glr.
If you download its PDF, put it in `pdfs/MacFadden_2026` so glr
can tie the citation to the right PDF.
Keys should be compliant to BibTeX formats and your filesystem
(so that the key can be a valid file and folder name).

## Usage

```r
# Open a library (you can have multiple)
lib <- glr_open("~/path/to/your/library")

# Finds each new paper's DOI in OpenAlex and writes the openalex ID into library.bib
lib <- glr_link(lib)

# Get reference lists for the papers in your library (sources) from OpenAlex
lib <- glr_sync_sources(lib)

# Find all the papers that cite any paper in your library
lib <- glr_sync_leading(lib)
```

- `glr_link()` adds `openalex = {W...}` to each entry that has data in OpenAlex.
For a paper not in OpenAlex, add `openalex = {none}` to its entry yourself.
- Running `glr_link()` and `glr_sync_sources()` only queries for new papers not
already in the `cache/` files.
- `glr_sync_leading()` looks up papers citing works in your library that have not
yet been search in the last `refresh` days (default is 30 days).

## Visualization features

```r
# Print method gives a summary of your library
lib

# An RShiny app
glr_app(lib)

# A network visualization only with visNetwork
glr_view(lib)

# Output works your library cites the most
glr_sources(lib)

# Output the most connected new papers
glr_leading(lib)
```

In the network:

- Library papers are colored by read status:
red is unread, gold is skimmed, green is read
- Sources are grey and leading papers are blue
- Double-click a paper to open its PDF, or its DOI page if no PDF
has been downloaded

## git

It is recommended to make your library a git repo for version control and
backup purposes.
Since `status.csv` and `library.bib` are plain text files it is advantageous
to apply version control, and generally pdfs in your library should not
change frequently.
