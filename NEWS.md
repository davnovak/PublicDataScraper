# PublicDataScraper 0.0.0.9000

- Add OSF, Figshare and BioStudies search adapters, with a separately selectable
  ArrayExpress collection scope and common-query translation.
- Add `get_metadata()`, `list_files()` and `download_files()` for these repositories,
  preserving native annotations and validating downloaded sizes/checksums.
- Add optional file inventories and bounded discovery, with explicit warnings for
  truncation and unavailable records. Retain native text for local matching.
- Include the new repositories in `search_all()` and `explain_query()` defaults.
- Validate FlowRepository connectivity; leave its adapter disabled after verified
  HTTPS fails. Document how to retry validation.
