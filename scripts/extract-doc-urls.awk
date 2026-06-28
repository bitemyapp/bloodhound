#!/usr/bin/env -S awk -f
# Extract (function, doc_url) pairs from a Haskell source file by reading the
# Haddock comment block immediately preceding each top-level function
# definition `name ::` or `name ::\n  ...`.
#
# Usage: awk -f scripts/extract-doc-urls.awk src/.../Client.hs

# Collect every input line so we can look backwards from function defs.
{ lines[NR] = $0 }

END {
    for (i = 1; i <= NR; i++) {
        l = lines[i]
        # Match a top-level function signature: starts at column 0 with a
        # lowercase identifier followed by `::`.
        if (l ~ /^[a-z_][a-zA-Z0-9_']*\ ::/) {
            fn = l
            sub(/\ ::.*/, "", fn)
            # Walk backwards collecting URL until we hit a non-comment line.
            url = ""
            for (j = i - 1; j >= 1; j--) {
                prev = lines[j]
                if (prev ~ /https:\/\/[^ \t<>]+/) {
                    # Extract the URL from the line.
                    u = prev
                    sub(/^.*https:\/\//, "https://", u)
                    sub(/[<>].*/, "", u)
                    # Strip a single trailing punctuation char if present
                    # (the URL line is usually `<...>.` or `<...>`).
                    sub(/[.,;:]$/, "", u)
                    url = u
                    break
                }
                # Stop at end of comment block.
                if (prev !~ /^--/ && prev !~ /^[ \t]*$/) break
            }
            if (url != "") print fn "\t" url
        }
    }
}
