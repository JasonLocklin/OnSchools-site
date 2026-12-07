# The site's steps (README.md, Building). `just --list` lists them.

set shell := ["bash", "-euo", "pipefail", "-c"]

# The pages of the schools in a CSV (school_number, school_name), their boards' pages and the selector's data.
pages schools="sample_schools.csv":
    Rscript make_pages.R {{schools}}

# `target`: a script of blocks/ (`results`) or --all (every script at once, an R process each). `schools`: pages (every page `just
# pages` wrote), sample (sample_schools.csv), one school's number, or a CSV with a school_number column.

# The blocks of the school pages (R/block_setup.R), into objects/ (or SCHOOL_SITE_OBJECTS).
build-objects target="--all" schools="pages":
    #!/usr/bin/env bash
    set -euo pipefail
    if [ "{{target}}" = "--all" ]; then
      pids=()
      for script in blocks/*.R; do Rscript "$script" {{schools}} & pids+=($!); done
      for pid in "${pids[@]}"; do wait "$pid"; done
    else
      Rscript "blocks/{{target}}.R" {{schools}}
    fi

# The site, in _site/, from the blocks as they are (no R work beyond putting them back), and its compressed copies.
render:
    quarto render
    Rscript _compress.R

# One school's page, from its blocks as they are: `just page 771686`, then open _site/schools/771686.html.
page school:
    quarto render schools/{{school}}.qmd

# The whole site from scratch: the pages of the schools in a CSV, every block of every school, then the render.
build schools="sample_schools.csv":
    just pages {{schools}}
    just build-objects --all pages
    just render

# The local maps' layers (osm/ontario_layers.gpkg) from OpenStreetMap's Ontario extract.
osm pbf:
    mkdir -p osm
    Rscript prepare_osm.R {{pbf}} osm/ontario_layers.gpkg

# The board areas (board_shapes.geojson) from Ontario GeoHub's School Board Boundaries.
boards zip="SchoolBoardBoundaries.zip":
    Rscript prepare_board_shapes.R {{zip}}
