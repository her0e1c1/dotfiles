package tmux

import "testing"

func TestURLPanesPreferCurrentThenRecentWindows(t *testing.T) {
	listing := "%1\t9\tapi:2.0\n%2\t10\tweb app:1.0\n%3\t9\tapi:2.1\n%1\t9\tlinked:1.0"
	panes := panesByActivity(listing, "%3")
	if len(panes) != 3 || panes[0].id != "%3" || panes[1].label != "web app:1.0" || panes[2].label != "api:2.0" {
		t.Fatalf("unexpected pane order or duplicate linked pane: %v", panes)
	}
}
