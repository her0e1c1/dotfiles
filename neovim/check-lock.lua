-- Compare the plugins installed in the container started by home/.local/bin/nvim with lazy-lock.json.
-- A plugin at another commit, or one installed but missing from the lockfile, exits non-zero.
-- nvim -l skips the user config, so use lazy.nvim's default paths, which the LazyVim starter keeps.
local root = vim.fs.joinpath(vim.fn.stdpath("data"), "lazy")
local lockfile = vim.fs.joinpath(vim.fn.stdpath("config"), "lazy-lock.json")
local lock = vim.json.decode(table.concat(vim.fn.readfile(lockfile), "\n"))
local failed = false

for name, type in vim.fs.dir(root) do
  if type == "directory" then
    local head = vim.trim(vim.fn.system({ "git", "-C", vim.fs.joinpath(root, name), "rev-parse", "HEAD" }))
    local want = lock[name] and lock[name].commit
    if head ~= want then
      failed = true
      io.stderr:write(("FAIL %s: installed %s, locked %s\n"):format(name, head, want or "nothing"))
    end
    lock[name] = nil
  end
end

for name in pairs(lock) do
  failed = true
  io.stderr:write(("FAIL %s: locked but not installed\n"):format(name))
end

os.exit(failed and 1 or 0)
