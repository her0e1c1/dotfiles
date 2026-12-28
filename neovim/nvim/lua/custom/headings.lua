local query = vim.treesitter.query.parse("markdown", "[(atx_heading) (setext_heading)] @heading")

return function()
  local buf = vim.api.nvim_get_current_buf()
  local file = vim.api.nvim_buf_get_name(buf)
  local root = vim.treesitter.get_parser(buf, "markdown"):parse()[1]:root()
  local items = {}

  for _, node in query:iter_captures(root, buf) do
    local row = node:range()
    local text = vim.api.nvim_buf_get_lines(buf, row, row + 1, false)[1]
    items[#items + 1] = { buf = buf, file = file, pos = { row + 1, 0 }, text = text }
  end

  Snacks.picker.pick({ title = "Markdown Headings", items = items, format = "text" })
end
