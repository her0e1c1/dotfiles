local function unmap(modes, keys)
  for _, key in ipairs(keys) do
    pcall(vim.keymap.del, modes, key)
  end
end

unmap({ "n" }, { "H", "L" })
unmap({ "n", "x" }, { "j", "k" })
unmap({ "n", "x", "o" }, { "n", "N" })
