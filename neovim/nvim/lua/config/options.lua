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
-- netrw のヘッダーを隠して一覧を見やすくする
vim.g.netrw_banner = 0
-- netrw を、サイズと更新時刻も出す長形式の一覧にする
vim.g.netrw_liststyle = 1
-- netrw のディレクトリ表示を毎回リフレッシュして前の状態を引きずらない
vim.g.netrw_fastbrowse = 0
-- netrw の標準ディレクトリ履歴を picker で使うため、履歴数を明示しておく
vim.g.netrw_dirhistmax = 50

-- === 自動処理 ===
local autoread_group = api.nvim_create_augroup("custom_autoread", { clear = true })
api.nvim_create_autocmd({ "BufEnter", "CursorHold", "CursorHoldI" }, {
  group = autoread_group,
  -- バッファを開き直さなくても外部変更を取り込めるよう、適切なタイミングでディスク上の更新を確認する。
  command = "if mode() != 'c' | checktime | endif",
})
