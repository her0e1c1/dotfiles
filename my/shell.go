package main

import (
	"fmt"
	"os"
	"strings"
)

var shell *os.File

func changeDirectory(path string, list bool) error {
	if shell == nil {
		_, err := fmt.Println(path)
		return err
	}
	if list {
		return runInShell("__my_cd", path)
	}
	return runInShell("builtin cd --", path)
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
