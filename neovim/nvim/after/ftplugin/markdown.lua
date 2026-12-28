vim.opt_local.linebreak = false
vim.opt_local.breakindent = true
vim.opt_local.breakindentopt = "list:-1"
vim.opt_local.formatlistpat = [[^\s*\(\d\+[.)]\|[-*+]\( \[[ x]\]\)\?\)\s\+]]

-- CHEATS: Pick a heading in the Markdown buffer
vim.keymap.set("n", "<leader>ss", require("custom.headings"), { buffer = true, desc = "Markdown Headings" })
