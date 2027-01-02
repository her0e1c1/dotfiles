package main

import (
	"os"

	"github.com/her0e1c1/dotfiles/my/internal/app"
)

func main() {
	os.Exit(app.Run(os.Args[1:]))
}
