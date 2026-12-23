#!/bin/bash

wolfram_app_dir=$1
mkdir -p ${wolfram_app_dir}

# Get the path where this script is located
script_path="$(
  cd -- "$(dirname "$0")" >/dev/null 2>&1
  pwd -P
)"

if [[ ! -d "${wolfram_app_dir}/QMeSderivation" ]]; then
  echo "Installing QMeS to ${wolfram_app_dir}/QMeSderivation"
  rm -rf ${script_path}/QMeS-Derivation-main
  unzip ${script_path}/QMeS.zip -d ${script_path} &>/dev/null
  mv ${script_path}/QMeS-Derivation-main ${wolfram_app_dir}/QMeSderivation
fi

# Pull x.y.z out of a PacletInfo.m read from stdin; 0.0.0 if there is none.
paclet_version() {
  local v
  v=$(sed -nE 's/(^|.*[^A-Za-z])Version"?[[:space:]]*->[[:space:]]*"([0-9][0-9.]*)".*/\2/p' | head -n1)
  echo "${v:-0.0.0}"
}

# Version of the package installed in a directory.
installed_version() {
  cat "$1/PacletInfo.m" 2>/dev/null | paclet_version
}

# version_ge A B -- true if A >= B. sort -V is not available on BSD sort.
version_ge() {
  [[ "$1" == "$2" ]] && return 0
  [[ "$(printf '%s\n%s\n' "$1" "$2" | sort -t. -k1,1n -k2,2n -k3,3n | head -n1)" == "$2" ]]
}

# FormTracer carries a minimum version: older ones abort when tracing some
# well-formed diagrams (see tests/CrossTests/GhostGluonFormTests.m). An
# installation that is too old is replaced, newer ones are kept.
# Keep the number in step with modules/TRACY/FormTracerVersion.m.
ft_required="2.3.8"
ft_dir="${wolfram_app_dir}/FormTracer"

ft_bundled=$(unzip -p "${script_path}/FormTracer.zip" 'FormTracer/PacletInfo.m' 2>/dev/null | paclet_version)

if ! version_ge "${ft_bundled}" "${ft_required}"; then
  echo "ERROR: dependencies/FormTracer.zip bundles FormTracer ${ft_bundled}, which is below" >&2
  echo "       the required ${ft_required}. Run dependencies/update_to_latest.sh to refresh it." >&2
  exit 1
fi

if [[ -d "${ft_dir}" ]]; then
  ft_have=$(installed_version "${ft_dir}")
  if ! version_ge "${ft_have}" "${ft_required}"; then
    echo "FormTracer ${ft_have} is installed at ${ft_dir}, but FunKit requires ${ft_required} or newer."
    if [[ -L "${ft_dir}" ]]; then
      # A symlinked development checkout. Renaming it would move the user's own
      # working tree out from under them, so refuse and let them update it.
      echo "  ${ft_dir} is a symlink, so it is left untouched." >&2
      echo "  Update the FormTracer checkout it points at to ${ft_required} or newer." >&2
      exit 1
    fi
    echo "  Moving the old installation to ${ft_dir}.${ft_have}.bak"
    rm -rf "${ft_dir}.${ft_have}.bak"
    mv "${ft_dir}" "${ft_dir}.${ft_have}.bak"
  fi
fi

if [[ ! -d "${ft_dir}" ]]; then
  echo "Installing FormTracer ${ft_bundled} to ${ft_dir}"
  rm -rf ${script_path}/FormTracer/
  unzip ${script_path}/FormTracer.zip -d ${script_path} &>/dev/null
  mv ${script_path}/FormTracer "${ft_dir}"
fi

# TensorBases carries a minimum version, too.
# From 1.3.0 on, TBMakePropagator expands the inverse propagator with all momenta
# incoming; older versions return every momentum-odd propagator dressing -- for
# instance the pslash dressing of the quark propagator -- with the wrong sign
# relative to the momentum-even ones, and do so silently.
tb_required="1.3.0"
tb_dir="${wolfram_app_dir}/TensorBases"

tb_bundled=$(unzip -p "${script_path}/TensorBases.zip" 'TensorBases-main/PacletInfo.m' 2>/dev/null | paclet_version)

if ! version_ge "${tb_bundled}" "${tb_required}"; then
  echo "ERROR: dependencies/TensorBases.zip bundles TensorBases ${tb_bundled}, which is below" >&2
  echo "       the required ${tb_required}. Run dependencies/update_to_latest.sh to refresh it." >&2
  exit 1
fi

if [[ -d "${tb_dir}" ]]; then
  tb_have=$(installed_version "${tb_dir}")
  if ! version_ge "${tb_have}" "${tb_required}"; then
    echo "TensorBases ${tb_have} is installed at ${tb_dir}, but FunKit requires ${tb_required} or newer."
    if [[ -L "${tb_dir}" ]]; then
      # A symlinked development checkout. Renaming it would move the user's own
      # working tree out from under them, so refuse and let them update it.
      echo "  ${tb_dir} is a symlink, so it is left untouched." >&2
      echo "  Update the TensorBases checkout it points at to ${tb_required} or newer." >&2
      exit 1
    fi
    echo "  Moving the old installation to ${tb_dir}.${tb_have}.bak"
    rm -rf "${tb_dir}.${tb_have}.bak"
    mv "${tb_dir}" "${tb_dir}.${tb_have}.bak"
    # The basis cache is deliberately not carried over: its serialisation format
    # changed between 1.1.6 and 1.3.0, so the first load rebuilds it.
    echo "  The basis cache is not carried over; the first load will rebuild it."
  fi
fi

if [[ ! -d "${tb_dir}" ]]; then
  echo "Installing TensorBases ${tb_bundled} to ${tb_dir}"
  rm -rf ${script_path}/TensorBases-main
  unzip ${script_path}/TensorBases.zip -d ${script_path} &>/dev/null
  mv ${script_path}/TensorBases-main "${tb_dir}"
fi
