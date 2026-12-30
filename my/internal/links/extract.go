package links

import (
	"net/url"
	"regexp"
	"strings"
	"unicode"
)

type entry struct {
	source, address, preview string
}

var webLink = regexp.MustCompile(`(?i)\bhttps?://[^\p{Z}\p{C}<>"'\x60\\「」『』【】。、，！？（）]+`)

func extractURLs(line string) []string {
	if !strings.Contains(line, "://") {
		return nil
	}
	var addresses []string
	for _, match := range webLink.FindAllString(line, -1) {
		address := strings.TrimRight(trimURLBrackets(match), ".,;:!?")
		parsed, err := url.Parse(address)
		if err == nil && parsed.Hostname() != "" {
			addresses = append(addresses, address)
		}
	}
	return addresses
}

func trimURLBrackets(value string) string {
	var round, square int
	for i, r := range value {
		switch r {
		case '(':
			round++
		case ')':
			round--
		case '[':
			square++
		case ']':
			square--
		case '{', '}':
			return value[:i]
		}
		if round < 0 || square < 0 {
			return value[:i]
		}
	}
	return value
}

func cleanText(s string) string {
	return strings.Map(func(r rune) rune {
		if unicode.IsControl(r) && r != '\n' {
			return ' '
		}
		return r
	}, s)
}
