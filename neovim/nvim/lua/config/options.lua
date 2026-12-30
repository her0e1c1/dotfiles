local opt = vim.opt

if vim.env.NVIM_HERE == "1" then
  vim.g.root_spec = { "cwd" }
end

opt.mouse = ""
opt.swapfile = false
opt.number = false
opt.relativenumber = false
opt.signcolumn = "no"
vim.g.snacks_animate = false
opt.conceallevel = 0
opt.spelllang = { "en", "cjk" }

vim.g.is_bash = 1
vim.filetype.add({ filename = { profile = "sh" } })

vim.g.netrw_banner = 0
vim.g.netrw_liststyle = 1
vim.g.netrw_fastbrowse = 0
vim.g.netrw_dirhistmax = 50

local autoread_group = vim.api.nvim_create_augroup("custom_autoread", { clear = true })
vim.api.nvim_create_autocmd({ "BufEnter", "CursorHold", "CursorHoldI" }, {
  group = autoread_group,
  command = "if mode() != 'c' | checktime | endif",
})
