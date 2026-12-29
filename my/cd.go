package main

import (
	"errors"
	"fmt"
	"os"
	"path/filepath"

	"github.com/spf13/cobra"
)

func cdCommand() *cobra.Command {
	return &cobra.Command{
		Use:   "cd [--] [directory]",
		Short: "Enter a directory or pick a recent one in fzf",
		Long: `Enter a directory by path, or use - to return to the previous directory.
Without a path, pick another visited directory in fzf. Use my hd <query>
to start the picker with a search.

Run eval "$(my init bash)" to change the current shell's directory.
Without Bash integration, the command prints the destination.`,
		Example: "  my cd\n  my cd ../src\n  my cd -\n  my cd -- -work",
		Args:    cobra.MaximumNArgs(1),
		RunE: func(cmd *cobra.Command, args []string) error {
			if len(args) == 0 {
				return enterRecentDirectory(cmd, nil)
			}
			if shell != nil {
				return changeDirectory(args[0])
			}
			return printDirectory(args[0])
		},
	}
}

func printDirectory(path string) error {
	if path == "-" {
		path = os.Getenv("OLDPWD")
		if path == "" {
			return errors.New("my cd: OLDPWD is not set")
		}
	}
	if path == "" {
		return errors.New("my cd: empty directory name")
	}
	absolute, err := filepath.Abs(path)
	if err != nil {
		return err
	}
	ok, err := matchesPath(absolute, true)
	if err != nil {
		return err
	}
	if !ok {
		return fmt.Errorf("my cd: not a directory: %s", path)
	}
	return changeDirectory(absolute)
}
