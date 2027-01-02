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

func TestParseMove(t *testing.T) {
	for _, test := range []struct {
		entry string
		moved int64
		ok    bool
	}{
		{"", 0, false},
		{"refs/heads/old@{99}", 99, true},
		{"HEAD@{100}", 100, true},
		{"refs/heads/new@{101}", 101, true},
	} {
		moved, ok, err := parseMove(test.entry)
		if err != nil || moved != test.moved || ok != test.ok {
			t.Errorf("parseMove(%q) = %v, %v, %v, want %v, %v, nil", test.entry, moved, ok, err, test.moved, test.ok)
		}
	}
	for _, entry := range []string{"missing", "HEAD@{99", "HEAD@{now}", "HEAD@{9223372036854775808}"} {
		if _, ok, err := parseMove(entry); err == nil || ok {
			t.Errorf("parseMove(%q) = %v, %v, want false and an error", entry, ok, err)
		}
	}
}
