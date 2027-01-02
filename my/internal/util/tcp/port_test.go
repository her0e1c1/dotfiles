package tcp_test

import (
	"strconv"
	"testing"

	"github.com/her0e1c1/dotfiles/my/internal/util/tcp"
)

func FuzzParsePort(f *testing.F) {
	for _, number := range []string{"", "0", "1", "080", "+80", "65535", "65536", "１２"} {
		f.Add(number)
	}
	f.Fuzz(func(t *testing.T, number string) {
		n, err := strconv.Atoi(number)
		valid := err == nil && n >= 1 && n <= 65535 && strconv.Itoa(n) == number
		got, parseErr := tcp.ParsePort(number)
		if (parseErr == nil) != valid {
			t.Fatalf("ParsePort(%q) accepted = %v, want %v", number, parseErr == nil, valid)
		}
		if valid && int(got) != n {
			t.Fatalf("ParsePort(%q) = %d, want %d", number, got, n)
		}
	})
}
