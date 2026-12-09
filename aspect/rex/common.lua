-- Helpers shared by the Lua files home.nix concatenates into init.lua. This
-- file comes first; the others are each wrapped in their own `do ... end`, so
-- only `pane` is visible across them.

local pane = {}

-- The block creator for terminals.
pane.TERMINAL = "com.superlogical.terminal"

-- A failed Rex call returns nil and an error message; raise it instead.
function pane.must(res, err)
  if err ~= nil then error(err, 0) end
  return res
end

-- Calls a terminal method on a block, raising on failure.
function pane.call(block_id, method, args)
  args = args or {}
  args.block_id = block_id
  return pane.must(rex.block.call(pane.TERMINAL, method, args))
end

-- The process in the terminal's foreground (falling back to the program the
-- terminal started), or nil when Rex can't tell.
function pane.foreground(block_id)
  local ok, proc = pcall(pane.call, block_id, "process")
  if not ok then return nil end
  return proc.foreground or proc.child
end

-- A process's program name, such as `pi` for /nix/store/…/libexec/pi/pi.
function pane.program(process)
  if process == nil then return nil end
  return ((process.argv0 or process.name or ""):match("([^/]+)$"))
end

-- Where the pane actually is: the foreground process's real cwd (e.g. an
-- agent that has cd'd), falling back to the directory the shell last
-- reported via OSC 7. Block calls go to the server that owns the session, so
-- for a remote pane this is a path on that host.
function pane.cwd(block_id)
  local fg = pane.foreground(block_id)
  if fg and fg.cwd then return fg.cwd end
  local ok, reported = pcall(pane.call, block_id, "pwd")
  local dir = ok and reported.pwd
  if dir then
    -- file://host/path -> /path, undoing percent-encoding.
    dir = dir:gsub("^file://[^/]*", "")
    dir = dir:gsub("%%(%x%x)", function(h) return string.char(tonumber(h, 16)) end)
    return dir
  end
  return nil
end

-- The names of the terminal modes currently on, as a set.
function pane.modes(block_id)
  local on = {}
  for _, mode in ipairs(pane.call(block_id, "modes").modes or {}) do
    if mode.set then on[mode.name] = true end
  end
  return on
end
