package perl

import (
	"bytes"
	"context"
	"os"
	"os/exec"
	"unicode/utf8"
)

func Replace(ctx context.Context, program string, original []byte) ([]byte, error) {
	args := []string{"-pE", program}
	if utf8.Valid(original) {
		args = append([]string{"-Mutf8", "-CSD"}, args...)
	}
	perl := exec.CommandContext(ctx, "perl", args...)
	perl.Stdin, perl.Stderr = bytes.NewReader(original), os.Stderr
	return perl.Output()
}
