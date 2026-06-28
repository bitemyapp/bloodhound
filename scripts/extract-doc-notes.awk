#!/usr/bin/env -S awk -f
# Extract (function, http-method-and-path) notes from a Haskell source file.
# The Haddock comment for each function typically says "... via
# @METHOD /path@ ...". We extract METHOD/path and print fn<TAB>note.

{ lines[NR] = $0 }

END {
    for (i = 1; i <= NR; i++) {
        l = lines[i]
        if (l ~ /^[a-z_][a-zA-Z0-9_']*\ ::/) {
            fn = l
            sub(/\ ::.*/, "", fn)
            # Walk backwards collecting the comment block; pick the FIRST
            # @METHOD /path@ match (closest to the top of the comment, which
            # is typically the canonical endpoint description).
            note = ""
            for (j = i - 1; j >= 1; j--) {
                prev = lines[j]
                if (prev !~ /^--/) break
                if (prev ~ /@(GET|POST|PUT|DELETE|PATCH|HEAD)[ \t]+(\/|\\\\)/) {
                    note_line = prev
                    pos = index(note_line, "@")
                    if (pos > 0) {
                        note_line = substr(note_line, pos + 1)
                        pos2 = index(note_line, "@")
                        if (pos2 > 0) {
                            note_line = substr(note_line, 1, pos2 - 1)
                        }
                    }
                    gsub(/\\\//, "/", note_line)
                    gsub(/\\\\/, "\\", note_line)
                    note = note_line  # keep overwriting; final value = top-most match
                }
            }
            if (note != "") print fn "\t" note
        }
    }
}
