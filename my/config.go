package main

import (
	"fmt"

	"github.com/spf13/cobra"
)

func configCommand() *cobra.Command {
	return withDefault(&cobra.Command{
		Use:     "config",
		Aliases: []string{"c"},
		Short:   "Open the settings of my in $EDITOR",
	},
		&cobra.Command{
			Use:   "edit",
			Short: "Open " + settingsPath + " in $EDITOR",
			Args:  cobra.NoArgs,
			RunE: func(cmd *cobra.Command, _ []string) error {
				path := inHome(settingsPath)
				exists, err := matchesPath(path, false)
				if err != nil {
					return err
				}
				if !exists {
					return fmt.Errorf("Please create %s first.", settingsPath)
				}
				return edit(cmd.Context(), path)
			},
		})
}
