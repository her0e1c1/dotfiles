package main

import (
	"fmt"
	"os"
	"strings"
)

var shell *os.File

func changeDirectory(path string) error {
	if shell == nil {
		_, err := fmt.Println(path)
		return err
	}
	_, err := fmt.Fprintf(shell, "builtin cd -- %s >/dev/null && __my_after_cd", shellQuote(path))
	return err
}

func runInShell(command string, args ...string) error {
	words := append(make([]string, 0, 1+len(args)), command)
	for _, arg := range args {
		words = append(words, shellQuote(arg))
	}
	_, err := fmt.Fprint(shell, strings.Join(words, " "))
	return err
}

func shellQuote(word string) string {
	return "'" + strings.ReplaceAll(word, "'", `'\''`) + "'"
}
