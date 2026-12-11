# River class from SUDOANG containing river segments from Britany and Loire

An S4 class see
[River](https://diadpath.github.io/eda3/reference/River-class.md)

## Usage

``` r
river_sudoang
```

## Format

In the slot `riversudoang@river` you find a data frame with the
following columns:

- idsegment:

  Identifier of the river segment (primary key), starts with letter PT
  in Portugal, SP in Spain, and FR in France

- lengthm:

  Length of the river segment (from node to node) in meters.

- nextdownidsegment:

  Identifier of the river segment located downtream from current river
  segment. It is null for sea nodes (issea = TRUE), and corresponds to
  the identifier of the river segment in another country when the river
  segment is a frontier segment (isfrontier = TRUE)

- downstreamids:

  Identifier of all idsegments dowstream, NULL for SUDOANG

- issea:

  If there are no next downstream river segments, this river segment is
  flowing into the sea or into an estuary (issea = TRUE).

- seaidsegment:

  Identifierof the most downstream river segment when this river segment
  is flowing into the sea. Endoreic streams or streams ending at the
  eastern frontier in France (Belgium, Luxemburg, Germany, Switzerland,
  Italy) have no seaidsegment

- isfrontier:

  If the river segment is a frontier segment (isfrontier = TRUE), next
  river segment dowstream will flow in another country.

- issource:

  If there are no riversegments upstream, this means it is a source
  river segment (issource = TRUE).

- isendoreic:

  If the river segment part of an endoreic stream, not flowing to the
  sea (isendoreic = TRUE). This attribute has been extended to all
  segments that are part of the endoreic system.

- isinternational:

  If the segment is part of an international basin (i.e. with segments
  in different countries) (isinternational = TRUE).

- cumnbdam:

  Cumulated number of dams between the sea and the river segment. This
  initial dataset will be further recalculated with the `Dam` class

- medianflowm3ps:

  Median discharge (module interannuel) calculated on the Theoretical
  Hydrographic Network (RHT) (Morel et al., 2019).

- surfaceunitbvm2:

  Land surface of the unit basin (m2) corresponding to one river
  segment. A catchment is split into unit catchment surrounding river
  segments.

- surfacebvm2:

  Land surface of the basin located upstream from the river segment (m2)
  including the unit basin of the segment.

- strahler:

  Stahler rank (the order is assigned for each river segment based on
  the hierarchy of streams).

- shreeve:

  Shreeve rank, or total number of source upstream the river segment.

- searegion:

  Initially codesea in the sudoang dataset, corresponds to Atlantic or
  Mediterranean

- basin:

  Name of the basin. In France corresponds to the name of the
  hydrographic sector lbsecteurh from the "Database on Thematic
  Cartography of the Water Agencies and the Ministry of the Environment"
  (BD Carthage) having the largest intersection with the segment

- riverwidthm:

  In France, the river width corresponds to the width of the stream in
  natural conditions (Morel et al., 2019)a. In Spain and Portugal, the
  river MERIT Hydrob wordwide (Yamazaki et al., 2019) and SUDAONG model
  (Mateo et al., 2026).

- wettedsurfacem2:

  Wetted surface of the river segment in m2. Corresponds to the
  riverwidthm \* lengthriverm of the river segment except when the river
  segment overlaps with other waterbodies. In France, it corresponds to
  the "theoretical surface" of the stream in a model where no alteration
  is brought to the stream. The true water surface are in the
  wettedsurfaceother, but you might want to access the
  waterbody_unitbvwater surface available for download for details. In
  any case, the streams for all three countries have been simplified so
  no branching or island exist.

- wettedsurfaceotherm2:

  Wetted surface (m2) of the waterbodies within the unit basin (simple
  basin that surrounds a river segment). The different waterbodies such
  as canal, rivers, lakes, reservoirs, lagoons have been split per unit
  basinsa. They correspond to estuaries, rivers, reservoirs, lagoons and
  lakes. The proportion of the length of each river segment free of
  waterbodies polygon has been computed in each river segment. This
  watersurface corresponding to the rivers (and contained in
  wettedsurfacem2) has been removed from wettedsurfaceotherm2. So that
  the wettedsurface that might be accessible to eels corresponds to
  wettedsurfaceotherm2 + wettedsurfacem2.

- lengthriverm:

  Total length (m) of the river from the farthest source.

- area:

  Area has been defined using various geographical units from river
  section to the whole stock. In the case of SUDOANG it corresponds to
  the Eel Management Unit (EMU)

- cumheightdam:

  Cumulated height of dams between the sea and the river segment. This
  initial dataset will be further recalculated with the `Dam` class

- slope:

  Slope of the river segment (France) or of the basin (Spain-Portugal).
  Corresponds to (rise/run) in mm. In France corresponds to the slope
  given in the Theoretical Hidrographic Network (RHT) divided by 1000
  (Pella et al., 2012).

- dis_m3_pyr_riveratlas:

  Annual minimum natural discharge from the WaterGAP v2.2 (Döll et
  al., 2019) in the RiverATLAS dataset (Linke et al., 2019).

- drought:

  No drought data available in France at the riversegment level

- area_sudo:

  Recruitment area from Drouineau et al., 2021

- dist_from_gibraltar_km:

  Coastal distance to Gibraltrar.

## Details

The river network data from sudoang See Atlas in zenodo for further
details https://doi.org/10.5281/zenodo.6021838 and Mateo et al. 2026 A
database of eels and their freshwater habitats in southwestern Europe

## Slots

- `river`:

  A table with the structure described below.

- `river_network`:

  "sudoang"

- `country`:

  NULL

- `area`:

  Two EMUs c("FR_Bret","Fr_Loir")

- `shp`:

  A shape with idsegment and geom

- `base`:

  Slot inherited from the Eda class, see
  [Eda](https://diadpath.github.io/eda3/reference/Eda-class.md) for
  details

- `traveled_segment`:

  A vector of segments when running stream_order. Logical(0)
