package view

import (
	"bytes"
	"context"
	"encoding/csv"
	"html/template"
	"net/http"
	"os"
	"path/filepath"
	"time"
)

const tablePage = `<!doctype html>
<html lang="en"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>{{.Name}}</title>
<style>
body{font:15px system-ui;color:#193238;margin:0;background:#f6f9f9}
header{display:flex;align-items:center;gap:18px;padding:20px 3vw}
h1{font-size:20px;margin:0}input{margin-left:auto;padding:9px;border:1px solid #b4c7cd;border-radius:6px}
main{margin:0 3vw;overflow:auto;max-height:82vh;border:1px solid #d3dfdf}
table{width:100%;border-spacing:0;text-align:left;background:white}
th,td{padding:9px 15px;border-bottom:1px solid #e5ecec;white-space:pre}
th{position:sticky;top:0;color:white;background:#18565b}
tr:nth-child(even){background:#f5f9fa}tr:hover{background:#e1f3eb}
</style>
<header><h1>{{.Name}}</h1>{{len .Rows}} rows
<input type="search" placeholder="Filter rows" aria-label="Filter rows"></header>
<main><table><thead><tr>{{range .Header}}<th>{{.}}</th>{{end}}</tr></thead>
<tbody>{{range .Rows}}<tr>{{range .}}<td>{{.}}</td>{{end}}</tr>{{end}}</tbody></table></main>
<script>
document.querySelector("input").oninput = event => {
 const query = event.target.value.toLowerCase()
 for (const row of document.querySelectorAll("tbody tr")) row.hidden = !row.textContent.toLowerCase().includes(query)
}
</script></html>`

func (o options) table(ctx context.Context, path string) error {
	data, err := os.ReadFile(filepath.Clean(path))
	if err != nil {
		return err
	}
	page, err := renderTable(filepath.Base(path), data)
	if err != nil {
		return err
	}
	const port = 8122
	return serve(ctx, o.address(port), "", http.HandlerFunc(func(w http.ResponseWriter, r *http.Request) {
		if r.URL.Path != "/" {
			http.NotFound(w, r)
			return
		}
		w.Header().Set("Cache-Control", "no-store")
		w.Header().Set("Content-Type", "text/html; charset=utf-8")
		http.ServeContent(w, r, "table.html", time.Time{}, bytes.NewReader(page))
	}))
}

func renderTable(name string, data []byte) ([]byte, error) {
	reader := csv.NewReader(bytes.NewReader(bytes.TrimPrefix(data, []byte("\xef\xbb\xbf"))))
	header, err := reader.Read()
	if err != nil {
		return nil, err
	}
	rows, err := reader.ReadAll()
	if err != nil {
		return nil, err
	}
	var page bytes.Buffer
	err = template.Must(template.New("csv").Parse(tablePage)).Execute(&page, struct {
		Name   string
		Header []string
		Rows   [][]string
	}{name, header, rows})
	return page.Bytes(), err
}
