package main

import (
	"context"
	"errors"
	"os"
	"regexp"
	"strings"
)

func pickProxyHost(ctx context.Context) (string, error) {
	data, err := os.ReadFile(inHome("~/.ssh/config"))
	if err != nil {
		return "", err
	}
	hosts := proxyHosts(string(data))
	if len(hosts) == 0 {
		return "", errors.New("my proxy: no literal Host entries in ~/.ssh/config. Pass an SSH host explicitly")
	}
	selected, err := fzf(ctx, hosts, "\n", "--prompt", "SSH Proxy > ", "--no-multi")
	if err != nil {
		return "", err
	}
	return selected[0], nil
}

var (
	sshHostLine = regexp.MustCompile(`(?im)^[ \t]*host(?:[ \t]*=[ \t]*|[ \t]+)(.+)$`)
	sshHostWord = regexp.MustCompile(`"[^"]*"|'[^']*'|\S+`)
)

func proxyHosts(config string) []string {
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
	return unique(hosts)
}
