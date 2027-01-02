package list

import (
	"fmt"
	"io"
	"slices"
	"strconv"
	"strings"
	"unicode"

	"github.com/mattn/go-runewidth"
)

type Table interface {
	Header() []string
	Rows() [][]string
}

const gap = 2

func Mark(current bool, name string) string {
	if current {
		return "* " + name
	}
	return "  " + name
}

func Format(table Table) (string, []string) {
	lines := Align(slices.Insert(table.Rows(), 0, table.Header()))
	return lines[0], lines[1:]
}

func Keyed(table Table, key func(int) string) (string, []string) {
	header, rows := Format(table)
	for i := range rows {
		rows[i] = key(i) + "\t" + rows[i]
	}
	return header, rows
}

func Align(cells [][]string) []string {
	width := runewidth.NewCondition()
	width.EastAsianWidth = false
	var widths []int
	for _, row := range cells {
		for i := range row {
			row[i] = escape(row[i])
			if i == len(widths) {
				widths = append(widths, 0)
			}
			widths[i] = max(widths[i], width.StringWidth(row[i]))
		}
	}
	lines := make([]string, len(cells))
	for n, row := range cells {
		var line strings.Builder
		for i, cell := range row {
			line.WriteString(cell)
			line.WriteString(strings.Repeat(" ", widths[i]-width.StringWidth(cell)+gap))
		}
		lines[n] = strings.TrimRight(line.String(), " ")
	}
	return lines
}

func Write(w io.Writer, table Table) error {
	header, rows := Format(table)
	if len(rows) == 0 {
		return nil
	}
	_, err := fmt.Fprintln(w, strings.Join(slices.Insert(rows, 0, header), "\n"))
	return err
}

func escape(cell string) string {
	if !strings.ContainsFunc(cell, unicode.IsControl) {
		return cell
	}
	quoted := strconv.Quote(cell)
	return quoted[1 : len(quoted)-1]
}
