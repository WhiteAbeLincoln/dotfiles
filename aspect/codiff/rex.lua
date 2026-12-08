-- Codiff's settings in Rex; the part `codiff setup rex` writes as codiff.lua.
-- codiff_open, defined just above from the codiff release, returns the
-- function that registers the "Toggle Codiff" and "Open Codiff" actions.
--
-- To change a setting, uncomment and edit it here, switch, then run
-- "rex config reload".
local codiff_settings = {
  -- key = "shift+cmd+r",    -- the key that opens and closes Codiff, or false for none
  -- placement = "split",    -- split, zoomed, overlay, or tab
  -- direction = "right",    -- of a split: right or down
  -- args = { "--agent", "pi" }, -- arguments Codiff always starts with
  -- agent = "pi",           -- an agent to start beside the review when only a shell runs
}

-- As upstream: if the action fails to load, the rest of Rex's configuration
-- still loads, and the key says why.
do
  local ok, err = pcall(function() codiff_open()(codiff_settings) end)
  if not ok then
    rex.action{ name = "codiff_toggle", title = "Toggle Codiff",
      run = function() error("codiff: " .. tostring(err), 0) end }
    local key = codiff_settings.key
    if key == nil then key = "shift+cmd+r" end
    if key then rex.bind(key, "codiff_toggle") end
  end
end
