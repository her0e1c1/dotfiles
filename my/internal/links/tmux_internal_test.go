package links

import (
	"slices"
	"testing"
)

func TestURLPanesPreferCurrentThenRecentWindows(t *testing.T) {
	listing := "%1\t9\tapi:2.0\n%2\t10\tweb app:1.0\n%3\t9\tapi:2.1\n%1\t9\tlinked:1.0"
	panes := panesByActivity(listing, "%3")
	if len(panes) != 3 || panes[0].id != "%3" || panes[1].label != "web app:1.0" || panes[2].label != "api:2.0" {
		t.Fatalf("unexpected pane order or duplicate linked pane: %v", panes)
	}
}

func TestPaneURLsPreviewNewestLinesFirst(t *testing.T) {
	const (
		oldest = "http://localhost:3000"
		middle = "https://example.org/a https://example.org/b"
		newest = "https://example.org/c"
		source = "[tmux] api:2.0"
	)
	got := paneURLs("api:2.0", oldest+"\nbefore\n"+middle+"\nafter\n"+newest)
	want := []entry{
		{source: source, address: newest, preview: "after\n" + newest},
		{source: source, address: "https://example.org/a", preview: "before\n" + middle + "\nafter"},
		{source: source, address: "https://example.org/b", preview: "before\n" + middle + "\nafter"},
		{source: source, address: oldest, preview: oldest + "\nbefore"},
	}
	if !slices.Equal(got, want) {
		t.Fatalf("paneURLs = %q, want %q", got, want)
	}
}
