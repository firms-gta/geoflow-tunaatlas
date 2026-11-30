#!/usr/bin/env bash
set -euo pipefail

# 1) CCP mode: if the platform overrides the command with the CCP entrypoint, it
# is used as is, so that it works on CCP and on the EDITO datalab
if [ "${1:-}" = "/ccp_data/ccp-entrypoint.sh" ]; then
  exec "$@"
fi

# 2) "processInputs" mode (EDITO or local): the injected environment variables are read
: "${path:=/ccp_data/outputs}"
: "${name:=majortunasall}"
: "${dimensions:=species_label,gear_type_label,fishing_fleet_label}"
: "${parameterfiltering:=}"
: "${Onebyspecies:=true}"

mkdir -p "$path"

exec Rscript ./workflow/netcdf/launching_netcdf_creation.R \
  --path "$path" \
  --name "$name" \
  --dimensions "$dimensions" \
  --parameter_filtering "$parameterfiltering" \
  --one_by_species "$Onebyspecies"
