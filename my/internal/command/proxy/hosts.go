package proxy

import (
	"context"
	"errors"
	"os"
	"regexp"
	"strings"

	"github.com/her0e1c1/dotfiles/my/internal/adapter/filesystem"
	"github.com/her0e1c1/dotfiles/my/internal/adapter/fzf"
	"github.com/her0e1c1/dotfiles/my/internal/core/lines"
)

func pickHost(ctx context.Context, pick fzf.Picker) (string, error) {
	data, err := os.ReadFile(filesystem.InHome(".ssh/config"))
	if err != nil {
		return "", err
	}
	hosts := parseHosts(string(data))
	if len(hosts) == 0 {
		return "", errors.New("my proxy: no literal Host entries in ~/.ssh/config. Pass an SSH host explicitly")
	}
	return pick.One(ctx, hosts, fzf.Plain("SSH Proxy", "connect"))
}

var (
	sshHostLine = regexp.MustCompile(`(?im)^[ \t]*host(?:[ \t]*=[ \t]*|[ \t]+)(.+)$`)
	sshHostWord = regexp.MustCompile(`"[^"]*"|'[^']*'|\S+`)
)

func parseHosts(config string) []string {
	var hosts []string
	for _, line := range sshHostLine.FindAllStringSubmatch(config, -1) {
		for _, word := range sshHostWord.FindAllString(line[1], -1) {
			if strings.HasPrefix(word, "#") {
				break
			}
			host := strings.Trim(word, `"'`)
			if !strings.HasPrefix(host, "-") && !strings.ContainsAny(host, "*?! \t") {
				hosts = append(hosts, host)
			}
		}
	}
	return lines.Unique(hosts)
}
