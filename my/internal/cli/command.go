package cli

import "github.com/spf13/cobra"

const (
	ListAction       = "list"
	PurgeAction      = "purge"
	UnavailableLabel = "unavailable"
)

func WithDefault(parent, action *cobra.Command, others ...*cobra.Command) *cobra.Command {
	parent.Args = action.Args
	parent.RunE = action.RunE
	parent.AddCommand(action)
	parent.AddCommand(others...)
	return parent
}
