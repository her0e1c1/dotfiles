-- Keep Vim's screen positions, logical-line motions and search direction after LazyVim loads.
local function unmap(modes, keys)
  for _, mode in ipairs(modes) do
    for _, key in ipairs(keys) do
      if vim.fn.maparg(key, mode) ~= "" then
        vim.keymap.del(mode, key)
      end
    end
  end
end

unmap({ "n" }, { "H", "L" })
unmap({ "n", "x" }, { "j", "k" })
unmap({ "n", "x", "o" }, { "n", "N" })
