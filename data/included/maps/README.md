# Author-provided China map files

These files replace generic `rnaturalearth` boundaries in every China-focused figure.

- `bou2_4l.shp`: boundary-line geometry used by the author plotting code, including administrative lines and islands;
- `全国数据.shp`: national boundary polygon used by the author plotting code;
- `na_ditu.csv`: 13 Hong Kong/Taiwan grid coordinates excluded from mainland gridded map layers;
- `.shx`, `.dbf`, `.prj`, and `.cpg`: required shapefile companion files.

The `.shp` geometry files are byte-for-byte copies of the uploaded author files. Companion files were generated solely so that `sf::st_read()` can open the shapefiles in a clean reviewer environment. `MAP_FILE_CHECKSUMS.csv` records hashes for all map files.

The China plotting scripts are:

```text
R/06_make_climate_attribution_figures.R
R/14_make_Figure1_and_province_diagnostics.R
```

Neither script uses `rnaturalearth` or downloads a replacement China boundary.
