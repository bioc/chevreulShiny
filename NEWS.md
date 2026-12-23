# chevreulShiny 1.6.1

## Bug fixes

* Several metadata variables can be plotted together, and `unite_metadata()`
  adds the combined column to the object (#1).
* Changing the embedding parameters recomputes the UMAP (#2).
* The marker table can be downloaded (#3).
* The differential expression module finds the compared cells (#4) and offers
  only tests that `sce_de()` supports (#15).
* Subsetting cells works, both by selection (#5) and by uploaded csv (#13).
* Metadata from an uploaded file is matched to cells by name. Files that do
  not cover every cell are rejected (#14).
* Database connections are closed when a session ends (#7).

## Internal changes

* Removed the unused cell cycle score module and an overridden copy of the
  metadata editor (part of #11).

# 2024-03-05: Readying for Bioc submission
# 2023-07-27: Updating chevreulShiny with more detailed function documentation
# 2023-06-22: renamed package from seuratTools to chevreul
