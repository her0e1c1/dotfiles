package view

import (
	"strings"
	"testing"
)

func TestRenderTable(t *testing.T) {
	page, err := renderTable("<page>.csv", []byte("\xef\xbb\xbfName,Note\nAda,\"a,b\"\nLin,<script>alert(1)</script>\n"))
	if err != nil {
		t.Fatal(err)
	}
	for _, want := range []string{
		"&lt;page&gt;.csv", "<th>Name</th>", "<td>a,b</td>",
		"&lt;script&gt;alert(1)&lt;/script&gt;",
	} {
		if !strings.Contains(string(page), want) {
			t.Errorf("missing %q", want)
		}
	}
	if _, err := renderTable("bad.csv", []byte("a,b\n1")); err == nil {
		t.Error("expected malformed CSV error")
	}
}
