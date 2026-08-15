# Included reviewer-reproduction data

The included-data workflow supports national, climate and emissions figures without access to confidential daily mortality records.

## Author China map inputs

All China-focused figures use:

```text
data/included/maps/bou2_4l.shp
data/included/maps/全国数据.shp
data/included/maps/na_ditu.csv
```

The repository does not use a generic `rnaturalearth` China outline. Shapefile companion files are stored beside each `.shp` file.

## Author grid and health inputs

```text
data/included/national/grid_to_province_reference.csv
data/included/national/m2s_1979_2020.csv
data/included/national/mort_prop_day_grid_all.csv
data/included/national/province_RR_lag0_2.csv
```

The grid reference contains the exact 3,660 province–longitude–latitude records used by the uploaded burden inputs. `m5`–`m9` are daily fractions of annual mortality for May–September.

## Frozen reviewer inputs

The national and climate files reproduce revision diagnostics and display items. They are not a substitute for the full raw derivation. The original city-level daily mortality records are not included and the epidemiological models are not refitted.

Before a public release, verify the redistribution terms of every included file. Where redistribution is not permitted, replace the file with access instructions, a checksum and an exact machine-readable schema.
