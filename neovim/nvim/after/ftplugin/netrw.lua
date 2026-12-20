-- netrw 標準のキーや <leader> のマッピングをこのバッファから呼び出す。
local function remap(lhs, rhs, desc)
  vim.keymap.set("n", lhs, rhs, { buffer = true, remap = true, silent = true, desc = desc })
end

remap("p", "-", "netrw Parent Directory")
remap("a", "%", "netrw Create File")
remap("o", "<leader>O", "netrw Directory History")
remap("b", "<leader>fb", "netrw Buffer Picker")
remap("f", "<leader>fF", "netrw Project Root Files")
remap("r", "<leader>fr", "netrw Recent Files")
remap("l", "<leader>l", "netrw Directory Entries Picker")

vim.keymap.set("n", "?", function()
  require("which-key").show({ global = false })
end, { buffer = true, silent = true, desc = "netrw Keymaps" })

vim.keymap.set("n", "g?", function()
  vim.cmd.help("netrw-browse-maps")
end, { buffer = true, silent = true, desc = "netrw Help" })
