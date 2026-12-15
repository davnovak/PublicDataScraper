# PublicDataScraper

This is an R helper for systematic review of openly available biological datasets deposited in [*Zenodo*](https://zenodo.org), [*GEO*](https://www.ncbi.nlm.nih.gov/geo/), [*ImmPort*](https://www.immport.org/shared/home), [*OSF*](https://osf.io), [*Figshare*](https://figshare.com), and [*BioStudies*](https://www.ebi.ac.uk/biostudies), including its [*ArrayExpress* collection](https://www.ebi.ac.uk/biostudies/arrayexpress).
Partially vibe-coded (no guarantees at this point).

It allows you to search the databases based on a **query string**, in which you specify search terms across different fields (*e.g.*, name of dataset or associated paper, keywords, author names, publication date).

## Quick start

Install *pak* in your R console: `install.packages("pak")`. Then install *PublicDataScraper*: `pak::pak("davnovak/PublicDataScraper")`, and load it: `library(PublicDataScraper)`.

### Step 1. Formulate a query

Next, formulate a **query (search term)**.
The example below looks for entries related to CAR T cells, requires that the assay be specified as "cytometry", "CyTOF", or "CITE-seq," and only looks for entries deposited in or after 2010.

```r
q <- paste(
  '("CAR T" OR CAR-T OR "chimeric antigen receptor")',
  'AND assay:(cytometry OR CyTOF OR "CITE-seq")',
  'AND date:[2010-01-01 TO *]'
)
```

To see how the query gets translated per database, use `explain_query(q)`.
The resulting table can list some fields in a *LocalOnly* column, which means they were not used for querying a specific database.
In particular, ImmPort doesn't allow `date`, which means that results that come back from it need to be additionally filtered by date locally.

### Step 2. Search for records across databases

Next, let's run the search.

```r
meta_hits <- search_all(q)
```

You can additionally filter the results to ensure any entries returned by the databases that don't match the query perfectly are removed.
But be careful: this can also remove entries for which some field was `NA`, which may be undesirable.

The first line below counts how many entries are technically not fully matched, of the ones that were fetched.
The second line does the filtering, if you choose to go through with it.

```r
count(meta_hits, `Database`, `QueryMatch`)
meta_match <- meta_hits %>% dplyr::filter(`QueryMatch`%in%TRUE)
```

### Step 3. Review the results

Finally, your results are in tabular form, as either `meta_match` (with the stringent filtering) or `meta_hits` (without it).

If you find that extra filters should be added, modify your query `q` and run the search again.
Expand the section below for a full explanation of how the queries are written and translated

### Retrieve files and full metadata

OSF, Figshare, BioStudies, and ArrayExpress support the same file and metadata
interfaces. Public access requires no account. Use OSF project/component GUIDs,
numeric Figshare item IDs, or BioStudies/ArrayExpress accessions.

```r
# ArrayExpress is a subset of BioStudies; select either scope for a search.
hits <- search_records(
  '"CITE-seq" AND organism:"Homo sapiens"',
  database = "ArrayExpress", max_records = 20, include_files = TRUE
)

# Complete native metadata, including protocols, sample annotations and links.
metadata <- get_metadata("E-MTAB-11549", "ArrayExpress")

# Data files, feature/barcode tables, and IDF/SDRF experimental metadata.
files <- list_files("E-MTAB-11549", "ArrayExpress")
files %>% select(Name, Size, Access, DownloadUrl)

# Select the protein measurements and their annotations explicitly.
selected <- files %>%
  filter(grepl("protein|\\.sdrf\\.txt$|\\.idf\\.txt$", Name))
downloaded <- download_files(
  selected, destdir = "data", max_bytes = 100 * 1024^2
)
downloaded %>% select(Name, LocalPath, DownloadStatus)

# Other repositories use the same functions.
osf_files <- list_files("m3kqa", "OSF")
figshare_files <- list_files("35270275", "Figshare")

# Optionally save the full native metadata as JSON.
jsonlite::write_json(metadata, "study_metadata.json", auto_unbox = TRUE,
                     pretty = TRUE, null = "null")
```

`list_files()` returns `Database`, `RecordId`, `FileId`, `Name`, `Path`,
`Size` in bytes, `DownloadUrl`, `Access`, `Checksum`, `ChecksumType`, and a
`Metadata` list column preserving each file's native annotations. OSF traverses
components and folders by default (`recursive = FALSE` limits this), with
`max_nodes` bounding traversal. BioStudies uses its paginated file index, including
files from external PageTab file lists. Figshare preserves restricted and link-only
entries, which `download_files()` skips; external study references such as ENA
accessions remain in `get_metadata()` rather than appearing as data downloads.

`download_files()` downloads selected direct public files over HTTPS, verifies
available byte sizes and MD5/SHA checksums, and uses temporary files so failed
transfers do not replace existing data. Existing files are verified and reused;
set `overwrite = TRUE` to replace them. Destination paths are grouped by database,
record and file IDs to prevent filename collisions. `max_bytes` checks declared
sizes before transfer; a finite limit rejects unknown sizes and is not a streaming
quota. Archives are downloaded intact, without automatic extraction.

Search results remain one row per repository record. New adapters retain flattened
native metadata in `SearchText` so local free-text matching can also examine
protocols and sample annotations beyond the display summary. `include_files = TRUE` adds
a `Files` list column for the new adapters; `file_type` predicates fetch inventories
automatically even without that column. A search hit alone does not guarantee a
usable dataset: inspect file inventories, access status, licenses and annotations.
For CITE-seq, verify that RNA **and** ADT/protein measurements and their matching
barcodes/features are available. A filename or an `.h5ad`/`.h5` extension alone
does not establish modality completeness.

`search_all()` now includes OSF, Figshare and BioStudies by default, with up to
1,000 records per new adapter. `max_records` changes this limit; truncation warns.
Figshare also has a finite search window: split broad queries when warned.
Full metadata and recursive inventories can require many requests, so use a small
limit while developing queries. Avoid selecting both BioStudies and ArrayExpress
unless duplicate coverage is intentional. Searches warn and identify stale or
inaccessible individual hits; `search_records()` retains these identifiers in its
`unavailable_records` attribute. Other API failures stop that adapter rather than
returning a silently incomplete inventory.

FlowRepository was **not enabled**: verified HTTPS failed because its certificate
had expired. See [validation results and retry instructions](docs/flowrepository-validation.md).

<details>
<summary>More on <strong>how to write queries</strong></summary>

## Query languages

Each database has its own **query language** that governs what the query strings should look like.
The resources below define those languages:

* *Zenodo*: [Zenodo search guide](https://zenodo.org/help/search)
* *GEO*: [E-utilities reference](https://www.ncbi.nlm.nih.gov/books/NBK25499/) (see *ESearch* section)
* *ImmPort*: [API documentation](https://docs.immport.org/apidocumentation/shareddataapi/search/) (see *Query Parameters*)

*PublicDataScraper* has its own **common query language** for these databases.
This allows it to translate the user's input query into the respective query languages.
Not all databases allow for the same level of detail, so the translation layer is not guaranteed lossless.
The documentation below explains rules for the translation.

### Common query language

| Element | Example | Meaning |
|---|---|---|
| word | `cytometry` | whole word, case-insensitive |
| wildcard | `cytomet*`, `CD?` | `*` = any characters, `?` = one character |
| phrase | `"chimeric antigen receptor"` | exact word sequence |
| field | `title:CyTOF`, `organism:"Homo sapiens"` | restrict to one field |
| field group | `assay:(CyTOF OR "CITE-seq")` | the field applies to every term inside |
| range | `date:[2010-01-01 TO *]`, `n_samples:[10 TO 200]` | inclusive; `*` = open end; dates may be `2010` or `2010-06` |
| Boolean | `AND`, `OR`, `NOT`, `( )` | upper case only; lower-case `and`/`or` are ordinary words |

Note the usage or `AND` and `OR`.
`"word1" AND "word2"` matches a record that has both words.
`"word1" OR "word2"` matches a record that has either one of them or both.

The operators bind in the order `NOT` > `AND` > `OR`, and terms written side by side are ANDed: `a b OR c` means `(a AND b) OR c`.
In local matching, spaces and hyphens are interchangeable, so `"CAR T"` also matches `CAR-T`.

Errors are explicit: an unknown field lists the valid ones, and `date:2010` asks for a range instead.

#### Fields

Database columns show what each field becomes there:

* **a field name or tag**: searched in that field;
* **ANY**: sent as free text, so it matches anywhere in the record (broader
  than the field);
* **–**: can't be searched there, so it is applied only by the local filter.

**Local column** is the column of the standardized results used by the local
filter.

| Field | Kind | Zenodo | GEO (Entrez tag) | ImmPort | Local column |
|---|---|---|---|---|---|
| `any` (default) | text | free text | free text | `term` | all text |
| `title` | text | `metadata.title` | `[TITL]` | `term` | `Title` |
| `description` | text | `metadata.description` | `[DESC]` | `term` | `Description` |
| `keywords` | text | `metadata.subjects.subject` | ANY | `term` | `Keywords` |
| `author` | text | `metadata.creators.person_or_org.name` | `[AUTH]` | – | `Creators` |
| `organism` | facet | ANY | `[ORGN]` | `species` | `Organism` |
| `assay` | facet | ANY | ANY | `assayMethod` | `AssayType` |
| `condition` | facet | ANY | ANY | `conditionOrDisease` | `Keywords` |
| `accession` | id | ANY | `[ACCN]` | `studyAccession` | `Accession` |
| `record_type` | text | `metadata.resource_type.id` | `[ETYP]` | – | `RecordType` |
| `file_type` | filetype | `files.entries.key:*.<ext>` | `[SFIL]` | – | `FileTypes` |
| `date` | date range | `metadata.publication_date` | `[PDAT]` | – | `PubDate` |
| `n_samples` | number range | – | `[NSAM]` | – | `NSamples` |

The same table is available in R as `field_map()`. To add or remap a field,
add a row there; the parser, compilers and local filter read it. A new database
also requires a compiler, retrieval adapter, and capability handling.

The additional mappings are:

| Field | OSF (Trove) | Figshare | BioStudies / ArrayExpress |
|---|---|---|---|
| `any` | title, description, subjects, creator names, identifiers | `:search_term:` | free text |
| `title` | `title` | `:title:` (broadened word query; phrase checked locally) | `title` |
| `description` | `description` | `:description:` | ANY |
| `author` | ANY | `:authors:` | `author` |
| `keywords`, `organism`, `assay`, `condition`, `accession` | ANY | ANY | ANY, except `accession` has its own field |
| `date` | local only; project creation date | posted/publication date | `release_date` |
| `record_type`, `file_type`, `n_samples` | local only | local only | local only |

New adapters apply `NOT` locally so differences between indexed and returned
metadata do not silently exclude records. OSF supports a trailing word-prefix
wildcard such as `cytomet*`; BioStudies/ArrayExpress support `*` and `?` within
single words. Other wildcard forms are local only. A query that relaxes to an unrestricted search is rejected: add a
supported positive term. In particular, `A OR unsupported_predicate` cannot safely
be reduced to `A`. OSF translates `AND`/`OR` to Trove's `+`/`|` syntax and scopes
discovery to projects and registrations. Mixed field expressions use a broader
union of text paths, then enforce title/description restrictions locally.
`explain_query(..., databases = c("OSF", "Figshare", "ArrayExpress"))` shows the
native requests and locally enforced fields without querying ImmPort.

Missing biological metadata and sample counts stay `NA`; file counts and cell
counts are never substituted for sample counts. ArrayExpress sample counts use
the deposited `Sample count` attribute. Unsupported predicates remain subject to
the existing three-valued local matching behavior.

API references: [OSF](https://developer.osf.io/),
[Trove search](https://share.osf.io/trove/docs),
[Figshare](https://docs.figshare.com/v2/), and
[BioStudies search and retrieval](https://www.ebi.ac.uk/biostudies/help).

Field meanings that differ between databases:

* **GEO `assay`** is ANY because GEO's `[DataSet Type]` is a fixed
  vocabulary ("Expression profiling by high throughput sequencing", …) with
  no entries for CITE-seq or cytometry.
* **ImmPort `date`** is the study's initial data release date, which ImmPort
  can't filter on, so it is applied locally.
* **ImmPort `n_samples`** is the study's actual enrollment, i.e. subjects,
  not samples.

#### How a query is executed

1. **Parse** into a syntax tree. `format_query(parse_query(q))` shows how
   the query was read.
2. **Relax per database.** Any part a database can't express is replaced by
   TRUE, or by FALSE under `NOT` so the negation stays TRUE. The server-side
   query therefore returns a superset and never misses records because of
   syntax limits. This covers:
   
   * unsupported fields (*e.g.*, `n_samples` on Zenodo);
   * `NOT` where the syntax lacks it (anywhere on ImmPort; on GEO, anywhere
     except as an AND member next to a positive term);
   * free-text substitutes under `NOT`. On Zenodo, `NOT organism:mouse`
     would become "not *mouse* anywhere", which is narrower, so it is
     dropped too.

   `explain_query()` lists these parts in the `LocalOnly` column.
3. **Compile** to the native syntax:

   * **Zenodo**: *Elasticsearch* query string. Values containing special
     characters are quoted, e.g. `"CAR-T"`.
   * **GEO**: *Entrez* syntax, with Entrez's binary `NOT` (`a NOT b`). Unless
     the query sets `record_type`, `AND gse[ETYP]` is added so only Series
     come back.
   * **ImmPort**: the search API ANDs every word of `term`, takes
     comma-separated values per facet as OR, and ANDs facets with `term`.
     It has no OR across different parts and no NOT, so the query is
     expanded into a union of requests (OR of ANDs), capped at 50.
     ORs over a single facet stay in one request
     (`assay:(CyTOF OR "CITE-seq")` → `assayMethod=CyTOF,CITE-Seq`).
     ImmPort facet values come from a controlled vocabulary.
     `fetch_immport_vocab()` downloads it, and each query value is
     expanded to the categories it matches, using the same matching as the
     local filter. For example, `assay:cytometry` becomes
     `Flow Cytometry,Spectral Flow Cytometry`. If the vocabulary can't be
     fetched, facets are applied locally only.
4. **Fetch & standardize** into one table with the same columns for every
   database.
5. **Evaluate locally.** `QueryMatch` re-applies the exact query to every
   record. Where a database maps a field to ANY, the local filter also
   searches that record's full text, so a field means the same thing on the
   server and locally. Missing metadata gives `NA`, using R's three-valued
   logic:
   * `QueryMatch%in%TRUE`: records that definitely match (strict);
   * `!(QueryMatch%in%FALSE)`: also keeps records that can't be ruled out
     (inclusive).

#### Caveats

* The local filter does whole-word [regular-expression](https://www.regular-expressions.info) matching. The servers
  also apply stemming and their own tokenization, so they can return
  records the local filter rejects. This is the intended behaviour: the
  local filter is the single, documented definition of a match.
* `NOT` on free text (`any`) is sent to Zenodo and GEO as is. The server
  searches more fields than the local text, so it can exclude slightly
  more than the local filter would.
* Range bounds are always inclusive; `{}` exclusive ranges aren't supported.
* GEO quoted phrases must exist in NCBI's phrase index. Otherwise NCBI drops
  them, and `fetch_geo_uids()` warns.

#### Sources for the field mappings

* Zenodo search guide (zenodo.org/help/search): `metadata.title` and
  `metadata.publication_date` ranges.
* InvenioRDM instance search guides: `metadata.description` and
  `files.entries.key` wildcards.
* GEO, "Querying GEO DataSets and GEO Profiles"
  (ncbi.nlm.nih.gov/geo/info/qqtutorial.html): all Entrez tags, and the
  `from:to[PDAT]` range syntax.
* ImmPort Shared Data API search docs (docs.immport.org): `term`,
  `pageSize`, `fromRecord` and facet parameters.

</details>
