-- Install every plugin at the commit in lazy-lock.json, and exit non-zero if any plugin failed.
-- `Lazy! restore` exits 0 even when a clone fails, which would leave the image without that plugin.
require("lazy").restore({ wait = true, show = false })

local failed = false
for name, plugin in pairs(require("lazy.core.config").plugins) do
  if require("lazy.core.plugin").has_errors(plugin) or not plugin._.installed then
    failed = true
    io.stderr:write(("\nFAIL %s: not installed at the locked commit\n"):format(name))
  end
end

vim.cmd(failed and "cquit 1" or "qall!")
