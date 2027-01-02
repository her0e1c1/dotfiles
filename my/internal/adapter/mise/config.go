package mise

import (
	"cmp"
	"context"
	"encoding/json"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/process"
)

func Configs(ctx context.Context) string {
	data, err := process.QuietOutput(ctx, "mise", "config", "ls", "--json")
	var configs []struct {
		Path string `json:"path"`
	}
	if err != nil || json.Unmarshal([]byte(data), &configs) != nil || configs == nil {
		return ""
	}
	var paths []string
	for _, config := range configs {
		if config.Path != "" {
			paths = append(paths, config.Path)
		}
	}
	return cmp.Or(strings.Join(paths, ", "), "none")
}
