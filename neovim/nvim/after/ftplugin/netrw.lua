local function remap(lhs, rhs, desc)
  vim.keymap.set("n", lhs, rhs, { buffer = true, remap = true, silent = true, desc = desc })
end

-- CHEATS: Open the entry in the current window
remap("o", "<CR>", "netrw Open")
-- CHEATS: Go to the parent directory
remap("p", "-", "netrw Parent Directory")
-- CHEATS: Create a file
remap("a", "%", "netrw Create File")
-- CHEATS: Pick a buffer
remap("b", "<leader>fb", "netrw Buffer Picker")
-- CHEATS: Find files from this directory / project root
remap("f", "<leader>ff", "netrw Find Files (Current Dir)")
remap("F", "<leader>fF", "netrw Find Files (Project Root)")
-- CHEATS: List entries in this directory / project root
remap("l", "<leader>l", "netrw Directory Entries (Current Dir)")
remap("L", "<leader>L", "netrw Directory Entries (Project Root)")

-- CHEATS: Show netrw keymaps
vim.keymap.set("n", "?", function()
  require("which-key").show({ global = false })
end, { buffer = true, silent = true, desc = "netrw Keymaps" })

-- CHEATS: Open `:help netrw-browse-maps`
vim.keymap.set("n", "g?", function()
  vim.cmd.help("netrw-browse-maps")
end, { buffer = true, silent = true, desc = "netrw Help" })
