-- netrw 標準のキーや <leader> のマッピングをこのバッファから呼び出す。
local function remap(lhs, rhs, desc)
  vim.keymap.set("n", lhs, rhs, { buffer = true, remap = true, silent = true, desc = desc })
end

remap("p", "-", "netrw Parent Directory")
remap("a", "%", "netrw Create File")
remap("b", "<leader>fb", "netrw Buffer Picker")
remap("f", "<leader>ff", "netrw Find Files (Current Dir)")
remap("F", "<leader>fF", "netrw Find Files (Project Root)")
remap("l", "<leader>l", "netrw Directory Entries (Current Dir)")
remap("L", "<leader>L", "netrw Directory Entries (Project Root)")

vim.keymap.set("n", "?", function()
  require("which-key").show({ global = false })
end, { buffer = true, silent = true, desc = "netrw Keymaps" })

vim.keymap.set("n", "g?", function()
  vim.cmd.help("netrw-browse-maps")
end, { buffer = true, silent = true, desc = "netrw Help" })
