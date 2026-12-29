#!/usr/bin/env bash
# SHETRAN Build Script for Linux
# Usage: ./build.sh [OPTIONS]

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

# Default values
BUILD_TYPE="Release"
CLEAN_BUILD=false
CLEAN_APP_ONLY=false
VERBOSE=false
JOBS="$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 1)"
GENERATE_FORD=false
DOCS_ONLY=false
BUILD_MANUAL=false
MANUAL_ONLY=false
COMPILER="gfortran"
RUN_TESTS=false
C_COMPILER=""

show_usage() {
    cat <<EOF
Usage: $(basename "$0") [OPTIONS]

Options:
  -t, --type TYPE         Build type: Debug, Release, or ReleaseNative (default: Release)
  -c, --compiler COMPILER Compiler: gfortran or ifx (default: gfortran)
  --clean                 Clean build directory before building
  --clean-app             Clean and rebuild SHETRAN only (keep external libraries)
  -v, --verbose           Verbose build output
  -j, --jobs N            Number of parallel jobs (default: ${JOBS})
  --ford                  Generate FORD documentation after a successful build
  --docs-only             Generate FORD documentation only (no compile)
  --manual                Build the PDFs of the manuals after a successful build
  --manual-only           Build the PDFs of the manuals only (no compile)
  --test                  Build and run the visualisation parser tests
  -h, --help              Show this help message

With gfortran, a C compiler of the same GCC major version is selected
automatically (gcc-<N>, then gcc/cc). Set CC to override; it must match.

Examples:
  $(basename "$0")
  $(basename "$0") -t Debug
  $(basename "$0") -t ReleaseNative -c ifx --clean
  $(basename "$0") -t Release --clean-app
  $(basename "$0") --ford
  $(basename "$0") --docs-only
  $(basename "$0") --manual-only
  $(basename "$0") -t Debug -c gfortran --test

Build Directory Structure:
  Debug builds:    build/debug/
  Release builds:  build/release/
  ReleaseNative:   build/release-native/
  Executable:      build/<type>/bin/shetran
  User manual:     build/manual/shetran_user_guide.pdf
EOF
}

require_command() {
    local cmd="$1"
    local msg="$2"
    if ! command -v "$cmd" >/dev/null 2>&1; then
        echo "ERROR: ${msg}" >&2
        exit 1
    fi
}

setup_ifx_environment_if_needed() {
    if command -v ifx >/dev/null 2>&1; then
        return 0
    fi

    local candidates=(
        "/opt/intel/oneapi/setvars.sh"
        "$HOME/intel/oneapi/setvars.sh"
    )

    for candidate in "${candidates[@]}"; do
        if [[ -f "$candidate" ]]; then
            # shellcheck disable=SC1090
            source "$candidate" >/dev/null 2>&1 || true
            if command -v ifx >/dev/null 2>&1; then
                return 0
            fi
        fi
    done

    return 1
}

compiler_major_version() {
    local version
    version="$("$1" -dumpversion 2>/dev/null)" || return 1
    echo "${version%%.*}"
}

# gfortran and the C compiler must come from the same GCC major version:
# LTO bytecode is not compatible across GCC releases, so mixing (for example)
# gcc-13 and gfortran-14 breaks HDF5's Fortran/C interface detection.
# Sets C_COMPILER to a gcc matching gfortran's major version.
select_matching_gcc() {
    local fortran_major
    fortran_major="$(compiler_major_version gfortran)" || {
        echo "ERROR: Could not determine gfortran version" >&2
        exit 1
    }

    # Respect an explicitly provided C compiler, but it must match gfortran.
    if [[ -n "${CC:-}" ]]; then
        local cc_major
        cc_major="$(compiler_major_version "$CC")" || {
            echo "ERROR: Could not determine version of C compiler from CC=${CC}" >&2
            exit 1
        }
        if [[ "$cc_major" != "$fortran_major" ]]; then
            echo "ERROR: CC=${CC} is GCC ${cc_major}, but gfortran is GCC ${fortran_major}." >&2
            echo "ERROR: Use a C compiler of the same major version (e.g. CC=gcc-${fortran_major})." >&2
            exit 1
        fi
        C_COMPILER="$CC"
        return 0
    fi

    local candidate candidate_major
    for candidate in "gcc-${fortran_major}" gcc cc; do
        if command -v "$candidate" >/dev/null 2>&1; then
            candidate_major="$(compiler_major_version "$candidate")" || continue
            if [[ "$candidate_major" == "$fortran_major" ]]; then
                C_COMPILER="$(command -v "$candidate")"
                return 0
            fi
        fi
    done

    echo "ERROR: No C compiler matching gfortran (GCC ${fortran_major}) found." >&2
    echo "ERROR: Install one, e.g.: sudo apt install gcc-${fortran_major}" >&2
    echo "ERROR: or point CC at a matching compiler, e.g.: CC=/path/to/gcc-${fortran_major} $(basename "$0") ..." >&2
    exit 1
}

generate_ford_docs() {
    echo "INFO: Generating FORD documentation..."
    require_command "ford" "ford command not found in PATH! Install FORD first (for example: pip install ford)."

    (cd "$SCRIPT_DIR" && ford -o docs/ford ./ford_project.md)
    echo "INFO: FORD documentation generated at docs/ford/index.html"
}

build_user_manual() {
    echo "INFO: Building the user manual..."
    require_command "cmake" "CMake not found! Please install CMake and add it to your PATH."
    cmake -P "$SCRIPT_DIR/cmake/BuildUserManual.cmake"
}

# Parse command line arguments
while [[ $# -gt 0 ]]; do
    case "$1" in
        -t|--type)
            [[ $# -ge 2 ]] || { echo "ERROR: Missing value for $1" >&2; show_usage; exit 1; }
            BUILD_TYPE="$2"
            shift 2
            ;;
        -c|--compiler)
            [[ $# -ge 2 ]] || { echo "ERROR: Missing value for $1" >&2; show_usage; exit 1; }
            COMPILER="$2"
            shift 2
            ;;
        --clean)
            CLEAN_BUILD=true
            shift
            ;;
        --clean-app)
            CLEAN_APP_ONLY=true
            shift
            ;;
        -v|--verbose)
            VERBOSE=true
            shift
            ;;
        -j|--jobs)
            [[ $# -ge 2 ]] || { echo "ERROR: Missing value for $1" >&2; show_usage; exit 1; }
            JOBS="$2"
            shift 2
            ;;
        --ford)
            GENERATE_FORD=true
            shift
            ;;
        --docs-only)
            DOCS_ONLY=true
            GENERATE_FORD=true
            shift
            ;;
        --manual)
            BUILD_MANUAL=true
            shift
            ;;
        --manual-only)
            MANUAL_ONLY=true
            shift
            ;;
        --test)
            RUN_TESTS=true
            shift
            ;;
        -h|--help)
            show_usage
            exit 0
            ;;
        *)
            echo "ERROR: Unknown option: $1" >&2
            show_usage
            exit 1
            ;;
    esac
done

echo "SHETRAN Build Script for Linux"
echo "================================"

cd "$SCRIPT_DIR"

# Validate build type
case "$BUILD_TYPE" in
    Debug|Release|ReleaseNative)
        ;;
    *)
        echo "ERROR: Invalid build type: $BUILD_TYPE" >&2
        echo "ERROR: Must be Debug, Release, or ReleaseNative" >&2
        exit 1
        ;;
esac

# Validate compiler
case "$COMPILER" in
    gfortran|ifx)
        ;;
    *)
        echo "ERROR: Invalid compiler: $COMPILER" >&2
        echo "ERROR: Must be gfortran or ifx" >&2
        exit 1
        ;;
esac

if $CLEAN_BUILD && $CLEAN_APP_ONLY; then
    echo "ERROR: --clean and --clean-app are mutually exclusive" >&2
    exit 1
fi

if $DOCS_ONLY || $MANUAL_ONLY; then
    echo "INFO: Running in documentation-only mode"
    if $GENERATE_FORD; then
        generate_ford_docs
    fi
    if $MANUAL_ONLY || $BUILD_MANUAL; then
        build_user_manual
    fi
    exit 0
fi

# Check for requested compiler
if [[ "$COMPILER" == "ifx" ]]; then
    echo "INFO: Checking for ifx compiler..."
    if ! setup_ifx_environment_if_needed; then
        echo "ERROR: ifx compiler not found in PATH." >&2
        echo "ERROR: Install Intel oneAPI and ensure ifx is available (or run setvars.sh)." >&2
        exit 1
    fi
    echo "INFO: Found ifx compiler"
else
    echo "INFO: Checking for gfortran compiler..."
    require_command "gfortran" "gfortran compiler not found in PATH!"
    echo "INFO: Found gfortran compiler"
    select_matching_gcc
    echo "INFO: Using matching C compiler: ${C_COMPILER}"
fi

# Check for CMake
require_command "cmake" "CMake not found! Please install CMake and add it to your PATH."
echo "INFO: Found CMake version: $(cmake --version | head -n 1 | awk '{print $3}')"

# Determine build directory
case "$BUILD_TYPE" in
    Debug)
        BUILD_DIR="build/debug"
        ;;
    ReleaseNative)
        BUILD_DIR="build/release-native"
        ;;
    *)
        BUILD_DIR="build/release"
        ;;
esac

echo "INFO: Build type:      $BUILD_TYPE"
echo "INFO: Compiler:        $COMPILER"
echo "INFO: Build directory: $BUILD_DIR"
echo "INFO: Parser tests:    $RUN_TESTS"

# Clean build directory if requested
if $CLEAN_BUILD; then
    echo "INFO: Cleaning build directory: $BUILD_DIR"
    rm -rf "$BUILD_DIR"
fi

# Clean only SHETRAN build artifacts if requested
if $CLEAN_APP_ONLY; then
    if [[ -d "$BUILD_DIR" ]]; then
        echo "INFO: Cleaning SHETRAN artifacts in: $BUILD_DIR"
        rm -f "$BUILD_DIR/bin/shetran"
        rm -rf "$BUILD_DIR/CMakeFiles/SHETRAN.dir"
        rm -f "$BUILD_DIR/test/bin/visualisation_read_tests"
        rm -rf "$BUILD_DIR/test/CMakeFiles/visualisation_read_tests.dir"
        find "$BUILD_DIR" -maxdepth 1 -type f \( -name "*.mod" -o -name "*.smod" \) -delete
    else
        echo "INFO: Build directory does not exist yet. --clean-app has nothing to clean."
    fi
fi

mkdir -p "$BUILD_DIR"
pushd "$BUILD_DIR" >/dev/null

SOURCE_PATH="../.."

echo "INFO: Configuring with CMake..."
CMAKE_ARGS=(
    -DCMAKE_BUILD_TYPE="$BUILD_TYPE"
    -DCMAKE_Fortran_COMPILER="$COMPILER"
    -DSHETRAN_BUILD_TESTS="$RUN_TESTS"
)
if [[ -n "$C_COMPILER" ]]; then
    CMAKE_ARGS+=(-DCMAKE_C_COMPILER="$C_COMPILER")
fi
echo "INFO: CMake arguments: ${CMAKE_ARGS[*]}"
cmake "${CMAKE_ARGS[@]}" "$SOURCE_PATH"

echo "INFO: Building SHETRAN..."
BUILD_ARGS=(--build . --target SHETRAN --parallel "$JOBS")
if $VERBOSE; then
    BUILD_ARGS+=(--verbose)
fi
cmake "${BUILD_ARGS[@]}"

if $RUN_TESTS; then
    echo "INFO: Building visualisation parser tests..."
    TEST_BUILD_ARGS=(--build . --target visualisation_read_tests --parallel "$JOBS")
    if $VERBOSE; then
        TEST_BUILD_ARGS+=(--verbose)
    fi
    cmake "${TEST_BUILD_ARGS[@]}"

    echo "INFO: Running visualisation parser tests..."
    ctest --output-on-failure -R '^visualisation_read\.'
fi

popd >/dev/null

echo
echo "SUCCESS: Build completed successfully!"
echo
echo "  Compiler:     $COMPILER"
echo "  Build type:   $BUILD_TYPE"
echo "  Build dir:    $BUILD_DIR"
echo "  Executable:   $BUILD_DIR/bin/shetran"
echo "  Parser tests: $RUN_TESTS"
echo

if $GENERATE_FORD; then
    generate_ford_docs
fi
if $BUILD_MANUAL; then
    build_user_manual
fi
