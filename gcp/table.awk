BEGIN { FS = "\t" }
{
  rows[NR] = $0
  for (i = 1; i < NF; i++) if (length($i) > width[i]) width[i] = length($i)
}
END {
  for (r = 1; r <= NR; r++) {
    n = split(rows[r], cells, FS)
    for (i = 1; i < n; i++) printf "%-*s  ", width[i], cells[i]
    print cells[n]
  }
}
