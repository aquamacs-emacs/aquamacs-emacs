#!/usr/bin/env bash
# check-signing.sh — verify Aquamacs code signing, notarization, and stapling
# Usage: ./check-signing.sh /path/to/Aquamacs.app
# Exits immediately on first failure.
# Step 0 adds a quarantine attribute to the app, so run this on a copy
# (e.g. one copied out of the mounted DMG with ditto), not on the build.

set -euo pipefail

APP="${1:?Usage: $0 /path/to/Aquamacs.app}"
MAIN_EXEC="$APP/Contents/MacOS/Aquamacs"

echo "Checking: $APP"

echo ""
echo "=== 0. Simulate quarantine ==="
xattr -w com.apple.quarantine "0083;00000000;test;" "$APP"
spctl --assess --verbose=4 --type exec "$APP"

echo ""
echo "=== 1. Stapling ==="
xcrun stapler validate "$APP"

echo ""
echo "=== 2. Gatekeeper assessment ==="
spctl --assess --verbose=4 --type exec "$APP"

echo ""
echo "=== 3. Code signature (deep + strict) ==="
codesign --verify --deep --strict --verbose=2 "$APP"

echo ""
echo "=== 4. Entitlements on main executable ==="
ENTITLEMENTS=$(codesign -d --entitlements - "$MAIN_EXEC" 2>&1)
echo "$ENTITLEMENTS"
grep -q "com.apple.security.automation.apple-events"             <<< "$ENTITLEMENTS" || { echo "missing: apple-events"; exit 1; }
grep -q "com.apple.security.cs.allow-jit"                        <<< "$ENTITLEMENTS" || { echo "missing: allow-jit"; exit 1; }
grep -q "com.apple.security.cs.disable-library-validation"       <<< "$ENTITLEMENTS" || { echo "missing: disable-library-validation"; exit 1; }
grep -q "com.apple.security.cs.allow-unsigned-executable-memory" <<< "$ENTITLEMENTS" || { echo "missing: allow-unsigned-executable-memory"; exit 1; }

echo ""
echo "=== 5. Unsigned nested code ==="
if codesign --verify --deep --strict "$APP" 2>&1 | grep -qi "not signed\|invalid\|failed"; then
    echo "unsigned or invalid nested code"; exit 1
fi

echo ""
echo "=== 6. pdmp files signed ==="
find "$APP" -name "*.pdmp" | while read -r f; do
    codesign --verify --verbose=2 "$f" || { echo "unsigned: $f"; exit 1; }
done

echo ""
echo "=== 7. Signing identity ==="
codesign -dv "$MAIN_EXEC" 2>&1 | grep -E "Authority|TeamIdentifier|Identifier"

echo ""
echo "=== 8. Architecture ==="
lipo -info "$MAIN_EXEC"

echo ""
echo "All checks passed."
