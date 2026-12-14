#!/bin/bash
#
# verify-release.sh — check a built Aquamacs.app before signing and
# distribution.
#
# Usage: aquamacs/build/verify-release.sh /path/to/Aquamacs.app
#
# For every Mach-O file in the bundle, checks:
#   - architectures (EXPECT_ARCHS, default "arm64 x86_64")
#   - minimum macOS in LC_BUILD_VERSION (MIN_VERSION, default 12.0)
#   - linked libraries are inside the bundle or the system
#     (@executable_path, @loader_path, @rpath, /usr/lib, /System);
#     this catches Homebrew (/opt/homebrew, /usr/local) and MacPorts
#     (/opt/local) paths
#   - no weak imports of undefined symbols, apart from WEAK_OK;
#     a weak import means the code uses a function newer than
#     MIN_VERSION, and it will be NULL on older macOS
# and in Info.plist: LSMinimumSystemVersion matches MIN_VERSION.
# If EXPECT_VERSION is set (e.g. "4.0 beta"), the bundle's
# CFBundleShortVersionString must match it.
#
# Reports every problem found, then exits 1 if there were any.

APP="${1:?Usage: $0 /path/to/Aquamacs.app}"
EXPECT_ARCHS="${EXPECT_ARCHS:-arm64 x86_64}"
MIN_VERSION="${MIN_VERSION:-12.0}"

# Intentional weak imports (one symbol per line).
# CGContextSetFontSmoothingStyle: upstream macfont.h declares it weak
# on purpose (a long-standing private function).
WEAK_OK="_CGContextSetFontSmoothingStyle"

if [ ! -d "${APP}/Contents" ]; then
    echo "verify-release: not an app bundle: ${APP}" >&2
    exit 2
fi

problems=0
problem() {
    echo "PROBLEM: $*"
    problems=$((problems + 1))
}

# Normalize "12" to "12.0" for comparison
case "${MIN_VERSION}" in
    *.*) ;;
    *) MIN_VERSION="${MIN_VERSION}.0" ;;
esac

expected_archs=$(echo ${EXPECT_ARCHS} | tr ' ' '\n' | sort | tr '\n' ' ')

echo "Checking ${APP}"
echo "  architectures: ${EXPECT_ARCHS}; minimum macOS: ${MIN_VERSION}"
echo

count=0
while IFS= read -r f; do
    file -b "$f" | grep -q "Mach-O" || continue
    count=$((count + 1))
    rel="${f#${APP}/}"

    archs=$(lipo -archs "$f" 2>/dev/null | tr ' ' '\n' | sort | tr '\n' ' ')
    if [ "${archs}" != "${expected_archs}" ]; then
        problem "${rel}: architectures '${archs% }', expected '${expected_archs% }'"
    fi

    for a in ${archs}; do
        minos=$(vtool -arch "$a" -show-build "$f" 2>/dev/null \
                    | awk '$1 == "minos" {print $2; exit}')
        if [ "${minos}" != "${MIN_VERSION}" ]; then
            problem "${rel} (${a}): minos '${minos:-none}', expected ${MIN_VERSION}"
        fi

        otool -arch "$a" -L "$f" 2>/dev/null | tail -n +2 \
            | awk '{print $1}' \
            | while IFS= read -r lib; do
                  case "${lib}" in
                      @executable_path/*|@loader_path/*|@rpath/*|/usr/lib/*|/System/*) ;;
                      *) echo "PROBLEM: ${rel} (${a}): links ${lib}" ;;
                  esac
              done > "${TMPDIR:-/tmp}/verify-release.$$"
        if [ -s "${TMPDIR:-/tmp}/verify-release.$$" ]; then
            cat "${TMPDIR:-/tmp}/verify-release.$$"
            problems=$((problems + $(wc -l < "${TMPDIR:-/tmp}/verify-release.$$")))
        fi

        weak=$(nm -m -arch "$a" "$f" 2>/dev/null \
                   | awk '/\(undefined\) weak external/ {print $4}' \
                   | grep -v -x -F "${WEAK_OK}")
        for sym in ${weak}; do
            problem "${rel} (${a}): weak import ${sym}"
        done
    done
done < <(find "${APP}/Contents" -type f \
              \( -perm -u+x -o -name '*.dylib' -o -name '*.so' -o -name '*.eln' \))
rm -f "${TMPDIR:-/tmp}/verify-release.$$"

echo "Checked ${count} Mach-O files."
if [ "${count}" -eq 0 ]; then
    problem "no Mach-O files found"
fi

PLIST="${APP}/Contents/Info.plist"
plist_min=$(/usr/libexec/PlistBuddy -c "Print :LSMinimumSystemVersion" "${PLIST}" 2>/dev/null)
if [ "${plist_min}" != "${MIN_VERSION}" ]; then
    problem "Info.plist LSMinimumSystemVersion '${plist_min}', expected ${MIN_VERSION}"
fi

plist_version=$(/usr/libexec/PlistBuddy -c "Print :CFBundleShortVersionString" "${PLIST}" 2>/dev/null)
echo "Info.plist CFBundleShortVersionString: ${plist_version}"
if [ -n "${EXPECT_VERSION}" ] && [ "${plist_version}" != "${EXPECT_VERSION}" ]; then
    problem "Info.plist version '${plist_version}', expected '${EXPECT_VERSION}'"
fi

echo
if [ "${problems}" -ne 0 ]; then
    echo "${problems} problem(s) found."
    exit 1
fi
echo "All checks passed."
