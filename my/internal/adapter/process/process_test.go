package process_test

import (
	"context"
	"testing"
	"time"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func TestQuietOutputReadsOutputThatArrivesAfterExit(t *testing.T) {
	ctx, cancel := context.WithTimeout(t.Context(), 10*time.Second)
	defer cancel()
	got, err := process.QuietOutput(ctx, "sh", "-c", "echo early; (sleep 0.3; echo late) &")
	if err != nil || got != "early\nlate" {
		t.Errorf("output = %q, %v", got, err)
	}
}
