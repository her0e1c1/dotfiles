package cli_test

import "testing"

func TestCSVViewer(t *testing.T) {
	setupCLI(t)
	stub(t, "csvlens", `printf '[%s]\n' "$@"`)
	checkEqual(t, runCLI(t, 0, "", "csv", "--filter", "New York", "--", "-city data.csv").out,
		"[--filter]\n[New York]\n[--]\n[-city data.csv]\n")
	stub(t, "csvlens", "cat")
	const data = "name,count\n東京,2\n"
	checkEqual(t, runCLI(t, 0, data, "csv").out, data)
	stub(t, "csvlens", "exit 42")
	runCLI(t, 42, "", "csv", "missing.csv")
}
