# AlphaEarth orientation reference

The AlphaEarth Foundations Satellite Embedding dataset is produced by Google
and Google DeepMind. This fixture is distributed under
[CC BY 4.0](https://creativecommons.org/licenses/by/4.0/).

`source-crop.tiff` contains a 5 × 5 base-resolution window from the published
2019 zone 1S tile. `gdal_translate -srcwin 1899 198 5 5` preserved the original
bottom-up geotransform and signed 8-bit values. `reference.csv` contains raw
values at two native UTM pixel centers. GDAL `gdallocationinfo -valonly -geoloc`
read them from the publisher's north-up VRT after its source reference was
replaced with the fully downloaded local GeoTIFF.

- [Original GeoTIFF](https://source.coop/tge-labs/aef/v1/annual/2019/1S/x8qqwcsisbgygl2ry-0000008192-0000000000.tiff)
- [Publisher's reference VRT](https://source.coop/tge-labs/aef/v1/annual/2019/1S/x8qqwcsisbgygl2ry-0000008192-0000000000.vrt)
