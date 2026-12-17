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

-- Keep only the first occurrence of each non-empty value.
local function unique(list)
  local items = {}
  local seen = {}

  for _, value in ipairs(list) do
    if value and value ~= "" and not seen[value] then
      seen[value] = true
      items[#items + 1] = value
    end
  end

  return items
end

-- Show one directory as a flat entry list. Selecting an item uses Snacks' default jump.
function M.entries(dir)
  local target_dir = dir or M.buffer_dir()
  local items = {}

  for name, type in vim.fs.dir(target_dir) do
    items[#items + 1] = {
      cwd = target_dir,
      dir = type == "directory",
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
    confirm = function(picker, item)
      Snacks.picker.actions.jump(picker, item, {})
    end,
  })
end

-- Pick subdirectories recursively via `fdfind` and open the selected one in netrw.
function M.subdirectories(opts)
  opts = opts or {}
  local target_dir = opts.dir or M.buffer_dir()
  local args = { "--hidden", "--strip-cwd-prefix", "--type", "d" }

  if opts.max_depth ~= nil then
    vim.list_extend(args, { "--max-depth", tostring(opts.max_depth) })
  end

  vim.list_extend(args, { "--exclude", ".git", "." })

  Snacks.picker.pick({
    title = opts.max_depth and ("Subdirectories (max depth " .. opts.max_depth .. ")") or "Subdirectories (recursive)",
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

-- netrw's in-memory history ring (g:netrw_dirhist_N), newest first.
local function history_from_session()
  local histmax = vim.g.netrw_dirhistmax or 0
  local histcnt = vim.g.netrw_dirhistcnt
  if histmax <= 0 or histcnt == nil then
    return {}
  end

  local dirs = {}
  for offset = 0, histmax - 1 do
    dirs[#dirs + 1] = vim.g["netrw_dirhist_" .. (histcnt - offset) % histmax]
  end
  return unique(dirs)
end

-- The history netrw saved to disk, used before netrw has loaded it into this session.
local function history_from_file()
  local file = io.open(vim.fs.joinpath(vim.fn.stdpath("data"), ".netrwhist"), "r")
  if not file then
    return {}
  end

  local dirs = {}
  for line in file:lines() do
    dirs[#dirs + 1] = line:match("^let g:netrw_dirhist_%d+%s*=%s*'(.*)'$")
  end
  file:close()
  return unique(dirs)
end

-- Show the saved directory history and reopen the chosen entry with netrw.
function M.netrw_history()
  local dirs = history_from_session()
  if #dirs == 0 then
    dirs = history_from_file()
  end
  if #dirs == 0 then
    vim.notify("No netrw directory history", vim.log.levels.INFO)
    return
  end

  Snacks.picker.pick({
    title = "netrw history",
    items = vim.tbl_map(function(dir)
      return { dir = dir, file = dir, text = dir }
    end, dirs),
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
