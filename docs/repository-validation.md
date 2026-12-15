# Live repository validation

Validated on December 14, 2026 (America/Los_Angeles) using R 4.6.0.

- **OSF:** searched Trove for cytometry projects and registrations; retrieved
  native metadata and embedded contributor names through API v2; traversed
  storage/folder inventories. Downloaded an actual FCS file from `m3kqa`, validated
  its declared size and SHA-256, and confirmed its FCS header. Verified metadata
  for registration `sjmd9` through the registrations endpoint.
- **Figshare:** searched API v3 for cytometry and retrieved file inventories.
  Confirmed FCS filenames, URLs, sizes and checksums for item `35270275`.
  Verified the public v2 detail fallback for institutional item `35315458`,
  downloaded its 21,616-byte Excel supplement, and checked its size and MD5.
- **BioStudies/ArrayExpress:** searched the scoped collection and the full
  BioStudies index, including accession lookup of `E-MTAB-11549`. Retrieved
  protocols, sample count/characteristics and the paginated file inventory.
  Downloaded its CITE-seq protein matrix (8,781,520 bytes), feature table,
  barcode table and SDRF sample annotation file, checking declared byte sizes.
  These files have no advertised checksum in the API response used here.

All transfers used the package's `download_files()` interface, with ordinary
HTTPS validation. Downloads were placed in a temporary directory, outside the
repository. Biological data were not added to the package or Git history.

Full RNA matrix downloads, multi-gigabyte transfers, private access and automatic
resolution of linked ENA studies were not part of these checks. File annotations
remain available to establish modality pairing; filenames alone are not proof.

To repeat the optional live checks against an installed copy of this version:

```sh
Rscript tools/smoke-public-repositories.R /tmp/pds-smoke
```

The script performs real API requests and downloads approximately 10 MB. Search
truncation warnings are expected because its discovery checks request only two
records. Repository contents and permissions may change over time.

FlowRepository's failed TLS validation is documented
[separately](flowrepository-validation.md).
