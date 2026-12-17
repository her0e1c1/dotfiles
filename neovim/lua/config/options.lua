-- https://www.lazyvim.org/configuration
-- ここによると、 lua/config/lazy.luaから呼び出しがある

local api = vim.api
local opt = vim.opt

-- === 基本設定 ===
-- マウスを無効にして、コピーできるようにする
opt.mouse = ""
-- swapファイルを作らない
opt.swapfile = false
-- 行番号非表示
opt.number = false
opt.relativenumber = false
opt.signcolumn = "no"
-- スクロールのアニメーションを無効化
vim.g.snacks_animate = false
-- mdの```を省略せずに表示
opt.conceallevel = 0
-- spell checkerが英語にしか対応していないため、日本語の文字列が常にエラーになるのを防ぐ
opt.spelllang = { "en", "cjk" }

-- === netrw ===
-- 組み込みファイラ netrw の見た目と操作感をここでまとめて調整する。
-- 表示設定と buffer-local keymap を近くに置いて、netrw の挙動をこの塊だけで理解できるようにする。
-- netrw のヘッダーを隠して一覧を見やすくする
vim.g.netrw_banner = 0
-- netrw を、サイズと更新時刻も出す長形式の一覧にする
vim.g.netrw_liststyle = 1
-- netrw のディレクトリ表示を毎回リフレッシュして前の状態を引きずらない
vim.g.netrw_fastbrowse = 0
-- netrw の標準ディレクトリ履歴を picker で使うため、履歴数を明示しておく
vim.g.netrw_dirhistmax = 50

-- lhs -> { rhs, desc }。remap = true なので rhs は他の keymap(<leader>...)や netrw の組み込み map を呼ぶ。
local netrw_remaps = {
  p = { "-", "netrw Parent Directory" },
  a = { "%", "netrw Create File" },
  o = { "<leader>O", "netrw Directory History" },
  b = { "<leader>fb", "netrw Buffer Picker" },
  f = { "<leader>fF", "netrw Project Root Files" },
  r = { "<leader>fr", "netrw Recent Files" },
  l = { "<leader>l", "netrw Directory Entries Picker" },
}

local function set_netrw_keymaps(buf)
  for lhs, map in pairs(netrw_remaps) do
    vim.keymap.set("n", lhs, map[1], { buffer = buf, remap = true, silent = true, desc = map[2] })
  end
  vim.keymap.set("n", "?", function()
    require("which-key").show({ global = false })
  end, { buffer = buf, silent = true, desc = "netrw Keymaps" })
  vim.keymap.set("n", "g?", function()
    vim.cmd.help("netrw-browse-maps")
  end, { buffer = buf, silent = true, desc = "netrw Help" })
end

-- netrw バッファを開いたときに上の keymap を適用する
local netrw_group = api.nvim_create_augroup("custom_netrw", { clear = true })
api.nvim_create_autocmd("FileType", {
  group = netrw_group,
  pattern = "netrw",
  callback = function(event)
    set_netrw_keymaps(event.buf)
  end,
})

-- === 自動処理 ===
local autoread_group = api.nvim_create_augroup("custom_autoread", { clear = true })
-- LazyVim はフォーカス復帰時にだけ確認するため、バッファの切り替え時と入力が止まったときにも
-- ディスク上の外部変更を確認する。
api.nvim_create_autocmd({ "BufEnter", "CursorHold", "CursorHoldI" }, {
  group = autoread_group,
  command = "if mode() != 'c' | checktime | endif",
})
