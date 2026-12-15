# FlowRepository validation

Checked on December 14, 2026 (America/Los_Angeles).

**Result: not added.** A request to
<https://flowrepository.org/developers> failed ordinary HTTPS verification:
`certificate verify failed: certificate has expired`. The same failure prevented
retrieving the official API specification over verified HTTPS. Certificate
verification was not disabled.

The reproducible R/httr2 probe also failed TLS validation, reporting
`SSL certificate problem: unable to get local issuer certificate` on this host.
The expired-certificate diagnosis above came from Python's independently
verified HTTPS request. Neither client established a verified API connection.

The public legacy client documents `/apisearch?client=...&query_term=...`,
`/list`, and `/list/{accession}`. A client ID belongs to its registered application;
PublicDataScraper does not reuse FlowRepositoryR's client ID. No client ID was
provided for this application. Search, metadata retrieval and an FCS transfer
therefore remain unvalidated.

To retry the connectivity check:

```sh
Rscript tools/validate-flowrepository.R
```

Once HTTPS is repaired, obtain an application client ID through the repository's
[developer registration instructions](https://flowrepository.org/images/pdf/FlowRepositoryAPI.pdf)
and set `FLOWREPOSITORY_CLIENT_ID` locally. The script can then probe search.
Before enabling an adapter, inspect returned XML, resolve a public dataset's
metadata and annotated FCS inventory, and verify an actual FCS download and its
checksum. Validate the search language's Boolean, phrase and field behavior rather
than assuming it matches the common query language.

References: [legacy search implementation](https://github.com/bioconductor-source/FlowRepositoryR/blob/devel/R/exported-functions.R),
[client ID registration note](https://github.com/bioconductor-source/FlowRepositoryR/blob/devel/R/settings.R).
