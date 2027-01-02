package tcp

import (
	"strconv"
	"strings"
)

func ParsePort(number string) (int, bool) {
	n, err := strconv.ParseUint(number, 10, 16)
	return int(n), err == nil && number[0] != '0'
}

func LocalURL(number string) string {
	return "http://localhost:" + number
}

func PortQuery(query string) bool {
	return query != "" && strings.Trim(query, "0123456789") == ""
}
