package git

import (
	"slices"
	"testing"
)

func TestParseVisits(t *testing.T) {
	tests := []struct {
		name, log string
		want      []branchVisit
	}{
		{"no reflog", "", []branchVisit{{0, "now"}, {0, "now"}}},
		{"no switches", "HEAD@{5}\tcommit: x\nHEAD@{3}\tcommit (initial): y", []branchVisit{{3, "now"}, {0, "now"}}},
		{
			"switches", "HEAD@{9}\tcheckout: moving from topic to main\nHEAD@{7}\tcommit: x\n" +
				"HEAD@{5}\tcheckout: moving from main to topic\nHEAD@{1}\tcommit (initial): y",
			[]branchVisit{{9, "main"}, {5, "topic"}, {1, "main"}, {0, "now"}},
		},
		{"lines without a date", "warning\nHEAD@{now}\tcheckout: moving from a to b", []branchVisit{{0, "now"}, {0, "now"}}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			if got := parseVisits(test.log, "now"); !slices.Equal(got, test.want) {
				t.Errorf("parseVisits() = %v, want %v", got, test.want)
			}
		})
	}
}
