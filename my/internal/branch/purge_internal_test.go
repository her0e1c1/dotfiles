package branch

import "testing"

func TestStaleReflog(t *testing.T) {
	for _, test := range []struct {
		entry string
		stale bool
	}{
		{"", true},
		{"refs/heads/old@{99}", true},
		{"HEAD@{100}", true},
		{"refs/heads/new@{101}", false},
	} {
		stale, err := staleReflog(test.entry, 100)
		if err != nil || stale != test.stale {
			t.Errorf("staleReflog(%q, 100) = %v, %v, want %v, nil", test.entry, stale, err, test.stale)
		}
	}
	for _, entry := range []string{"missing", "HEAD@{99", "HEAD@{now}", "HEAD@{9223372036854775808}"} {
		if stale, err := staleReflog(entry, 100); err == nil || stale {
			t.Errorf("staleReflog(%q, 100) = %v, %v, want false and an error", entry, stale, err)
		}
	}
}
