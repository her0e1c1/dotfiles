require("lazy").restore({ wait = true, show = false })

local failed = false
for name, plugin in pairs(require("lazy.core.config").plugins) do
  if require("lazy.core.plugin").has_errors(plugin) or not plugin._.installed then
    failed = true
    io.stderr:write(("\nFAIL %s: not installed at the locked commit\n"):format(name))
  end
end

require("lazy").load({ plugins = { "blink.cmp" } })
local matcher = vim.wait(60000, function()
  return pcall(require, "blink.cmp.fuzzy.rust")
end, 200)
if not matcher then
  failed = true
  io.stderr:write("\nFAIL blink.cmp: the fuzzy matcher was not downloaded\n")
end

vim.cmd(failed and "cquit 1" or "qall!")
