-- Directory-oriented Snacks pickers and the helpers they share.
local M = {}

function M.cwd()
  return vim.uv.cwd() or vim.fn.getcwd()
end

-- Resolve the directory that should act as "here" for picker actions.
-- netrw buffers store a directory directly, normal file buffers use the file's parent directory,
-- and unnamed or non-file buffers (terminal, help, plugin buffers with a `scheme://` name)
-- fall back to the current working directory.
function M.buffer_dir()
  if vim.bo.filetype == "netrw" and (vim.b.netrw_curdir or "") ~= "" then
    return vim.b.netrw_curdir
  end

  local path = vim.api.nvim_buf_get_name(0)
  if path == "" or vim.bo.buftype ~= "" then
    return M.cwd()
  end
  if vim.fn.isdirectory(path) == 1 then
    return path
  end
  return vim.fs.dirname(path)
end

-- Show one directory as a flat entry list. Selecting an item uses Snacks' default jump.
function M.entries(dir)
  local target_dir = dir or M.buffer_dir()
  local items = {}

  for name, kind in vim.fs.dir(target_dir) do
    items[#items + 1] = {
      cwd = target_dir,
      dir = kind == "directory",
      file = name,
      text = name,
    }
  end

  table.sort(items, function(a, b)
    return a.file < b.file
  end)

  Snacks.picker.pick({
    title = "Dir Entries",
    items = items,
    format = "file",
    formatters = { file = { filename_only = true } },
  })
end

-- Pick subdirectories recursively via `fdfind` and open the selected one in netrw.
function M.subdirectories(opts)
  opts = opts or {}
  local target_dir = opts.dir or M.buffer_dir()
  local args = { "--hidden", "--strip-cwd-prefix", "--type", "d" }
  local title = "Subdirectories (recursive)"

  if opts.max_depth then
    title = "Subdirectories (max depth " .. opts.max_depth .. ")"
    vim.list_extend(args, { "--max-depth", tostring(opts.max_depth) })
  end

  vim.list_extend(args, { "--exclude", ".git", "." })

  Snacks.picker.pick({
    title = title,
    format = "file",
    finder = function(_, ctx)
      return require("snacks.picker.source.proc").proc({
        cmd = "fdfind",
        cwd = target_dir,
        args = args,
        transform = function(item)
          item.cwd = target_dir
          item.dir = true
          item.file = item.text
        end,
      }, ctx)
    end,
    confirm = function(picker, item)
      if not item then
        return
      end
      picker:close()
      vim.cmd.edit(vim.fs.joinpath(target_dir, item.file))
    end,
  })
end

-- netrw sources its saved history only when it first opens a directory. Source the same file
-- earlier, from where Neovim's netrw saves it, so the previous session's history shows right away.
local function load_saved_history()
  if vim.g.netrw_dirhistcnt ~= nil then
    return
  end
  local file = vim.fs.joinpath(vim.fn.stdpath("state"), "netrw", ".netrwhist")
  if vim.uv.fs_stat(file) then
    vim.cmd.source(file)
  end
end

-- Walk netrw's history ring newest first, keeping only the latest visit to each directory.
-- Sessions in every directory share the history, but the container sees only the current one. Skip a
-- missing directory, because it would open as an empty file.
local function history_items()
  load_saved_history()
  local size = vim.g.netrw_dirhistmax or 0
  local newest = vim.g.netrw_dirhistcnt
  if newest == nil then
    return {}
  end

  local items, seen = {}, {}
  for offset = 0, size - 1 do
    local index = (newest - offset) % size
    local dir = vim.g["netrw_dirhist_" .. index]
    if dir and dir ~= "" and not seen[dir] and vim.fn.isdirectory(dir) == 1 then
      seen[dir] = true
      items[#items + 1] = { dir = dir, file = dir, text = dir }
    end
  end
  return items
end

-- Show the saved directory history and reopen the chosen entry with netrw.
function M.netrw_history()
  local items = history_items()
  if #items == 0 then
    vim.notify("No netrw directory history", vim.log.levels.INFO)
    return
  end

  Snacks.picker.pick({
    title = "netrw history",
    items = items,
    preview = function(ctx)
      require("snacks.picker.preview").cmd({ "ls", "-lA", "--color=always", ctx.item.dir }, ctx, { pty = true })
    end,
    format = "file",
    confirm = function(picker, item)
      picker:close()
      vim.cmd.edit(item.dir)
    end,
  })
end

return M
