package main

import (
	"errors"
	"slices"
	"strings"
)

// Dispatch, the help and Tab completion all read this table.
type command struct {
	names []string
	usage string // Follows "my " in the help.
	// The words allowed right after the name. Without any, run checks its own arguments.
	actions []string
	// For commands without actions, choices gets an empty action and all arguments.
	choices func(action string, words []string) []string
	// Print the help of every command after a mistake, not only this usage.
	fullHelp bool
	run      func(name string, args []string) error
}

const replaceUsage = "replace FILE_PATTERN SUBSTITUTION... [-y | --dry-run]"

var commands = []command{
	{
		names: []string{"command_history", "ch"},
		// One line covers the three histories that support the same actions.
		usage:    "{command_history|ch|directory_history|dh|file_history|fh} {edit | list [term ... [--delete]] | copy [query] | delete [query] | clean}",
		actions:  []string{"edit", "list", "copy", "delete", "clean"},
		choices:  deletionChoices,
		fullHelp: true,
		run:      commandHistory,
	},
	{
		names:    []string{"directory_history", "dh"},
		usage:    "{directory_history|dh} cd [query]",
		actions:  []string{"edit", "list", "copy", "delete", "clean", "cd"},
		choices:  directoryChoices,
		fullHelp: true,
		run:      directoryHistory,
	},
	{
		names:    []string{"file_history", "fh"},
		usage:    "{file_history|fh} open [query]",
		actions:  []string{"edit", "list", "copy", "delete", "clean", "open"},
		choices:  deletionChoices,
		fullHelp: true,
		run:      fileHistory,
	},
	{
		names:    []string{"repository_history", "rh"},
		usage:    "{repository_history|rh} [list [term ...] | cd [query] | copy [query]]",
		actions:  []string{"list", "cd", "copy"},
		fullHelp: true,
		run:      repositoryHistory,
	},
	{
		names:    []string{"branch_history", "bh"},
		usage:    "{branch_history|bh} [list [--all] [term ...] | copy [--all] [query] | switch [query]]",
		actions:  []string{"list", "copy", "switch"},
		choices:  branchChoices,
		fullHelp: true,
		run:      branchHistory,
	},
	{
		names:   []string{"port", "pt"},
		usage:   "{port|pt} [list [PORT] | {find|open|info|cd|kill} PORT | pick [info|open|cd]]",
		actions: []string{"list", "kill", "find", "open", "info", "cd", "pick"},
		choices: portChoices,
		run:     port,
	},
	{names: []string{"ip"}, usage: "ip [local|global]", actions: []string{"local", "global"}, run: ip},
	{names: []string{"go"}, usage: "go [query]", run: navigate},
	{names: []string{"replace"}, usage: replaceUsage, choices: replaceChoices, run: replace},
	{names: []string{"env"}, usage: "env", run: env},
	{names: []string{"doctor"}, usage: "doctor", run: doctor},
}

func findCommand(name string) (command, bool) {
	i := slices.IndexFunc(commands, func(c command) bool { return slices.Contains(c.names, name) })
	if i < 0 {
		return command{}, false
	}
	return commands[i], true
}

func help() string {
	var lines []string
	for _, c := range commands {
		if c.usage != "" {
			lines = append(lines, "my "+c.usage)
		}
	}
	return "Usage: " + strings.Join(lines, "\n       ")
}

// Handlers return this for wrong arguments. They cannot read the table that lists them.
var errUsage = errors.New("wrong arguments")

func dispatch(args []string) error {
	if len(args) == 0 {
		return usage(help())
	}
	name, words := args[0], args[1:]
	c, ok := findCommand(name)
	if !ok {
		return usage(help())
	}
	err := errUsage
	if len(words) == 0 || c.actions == nil || slices.Contains(c.actions, words[0]) {
		err = c.run(name, words)
	}
	if err != errUsage {
		return err
	}
	if c.fullHelp {
		return usage(help())
	}
	return usage("Usage: my " + c.usage)
}
