-- Actions for opening the focused pane's directory in Zed.
--
-- Like all config actions in Rex for Mac, these run on the Mac, even when the
-- focused session is on a remote host. A remote pane's directory is opened
-- through Zed's SSH remoting (`zed ssh://...`), using the host's ssh://
-- endpoint from Rex's host list; Zed makes its own SSH connection and prompts
-- for any password or passphrase itself.
--
-- Local commands (`zed`, `rex`) are looked up through the user's login shell,
-- so they are found wherever they are installed on this machine: the
-- app-launched Rex server only has the system PATH. Where Zed isn't
-- installed, the action fails with the shell's error.

local terminal = "com.superlogical.terminal"

-- Runs a single command on this machine through the login shell. The
-- argument is passed in the environment rather than interpolated, so the
-- command stays valid in any shell $SHELL may be (zsh, bash, fish) and needs
-- no quoting.
local function login_shell(command, arg)
  local shell = os.getenv("SHELL") or "/bin/sh"
  local r, err = rex.exec({ shell, "-l", "-c", command },
    { cwd = os.getenv("HOME"), env = { REX_ZED_ARG = arg }, timeout = 10 })
  if r == nil then error(err, 0) end
  return r
end

-- Where the focused pane actually is: the foreground process's real cwd
-- (e.g. an agent that has cd'd), falling back to the directory the shell last
-- reported via OSC 7. Block calls go to the server that owns the session, so
-- for a remote pane this is a path on that host.
local function focused_cwd(block_id)
  local proc = rex.block.call(terminal, "process", { block_id = block_id })
  if proc then
    local fg = proc.foreground or proc.child
    if fg and fg.cwd then return fg.cwd end
  end
  local reported = rex.block.call(terminal, "pwd", { block_id = block_id })
  local dir = reported and reported.pwd
  if dir then
    -- file://host/path -> /path, undoing percent-encoding.
    dir = dir:gsub("^file://[^/]*", "")
    dir = dir:gsub("%%(%x%x)", function(h) return string.char(tonumber(h, 16)) end)
    return dir
  end
  return nil
end

-- The nearest ancestor of `dir` (inclusive) containing a `.git` entry, or
-- nil. `.git` may be a directory or, for worktrees and submodules, a file.
-- Listing goes through the pane's own server, so this works for remote panes
-- without a separate SSH connection.
local function git_root(block_id, dir)
  local path = dir
  while true do
    local listing = rex.block.call(terminal, "list_dir",
      { block_id = block_id, path = path, files = true, prefix = ".git" })
    if listing and listing.status == "ok" then
      for _, entry in ipairs(listing.entries or {}) do
        if entry.name == ".git" then return path end
      end
    end
    if path == "/" then return nil end
    path = path:gsub("/[^/]*$", "")
    if path == "" then path = "/" end
  end
end

-- The ssh:// endpoint (e.g. ssh://user@host:port) of the Rex host labelled
-- `server`. ctx.server holds the host's label. rex.call would ask the
-- session's (remote) server, whose host list is its own, so ask this
-- machine's server through the CLI instead.
local function ssh_endpoint(server)
  local r = login_shell("rex hosts --json", "")
  if not r.ok then error("rex hosts: " .. r.stderr, 0) end
  local listing, err = rex.json.decode(r.stdout)
  if listing == nil then error("rex hosts: " .. err, 0) end
  for _, entry in ipairs(listing.hosts or {}) do
    local host = entry.host or {}
    if host.label == server or host.id == server then
      for _, endpoint in ipairs(host.endpoints or {}) do
        if endpoint:match("^ssh://") then return (endpoint:gsub("/+$", "")) end
      end
      error("Rex host " .. server .. " has no ssh:// endpoint for Zed to use", 0)
    end
  end
  error("Rex host " .. server .. " not found in this machine's host list", 0)
end

-- Opens a new Zed window on the pane's directory, or on the enclosing git
-- worktree's root when `project` is set and there is one.
local function open_in_zed(ctx, project)
  if not ctx.block_id then error("no focused pane", 0) end
  local dir = focused_cwd(ctx.block_id)
  if not dir then error("could not determine the pane's directory", 0) end

  if project then
    dir = git_root(ctx.block_id, dir) or dir
  end

  local target = dir
  if ctx.server then
    target = ssh_endpoint(ctx.server) .. dir
  end

  local r = login_shell('zed -n "$REX_ZED_ARG"', target)
  if not r.ok then error(r.stderr, 0) end
end

rex.action{
  name        = "open_project_in_zed",
  title       = "Open Project in Zed",
  description = "Open the focused pane's git project (or its directory, outside git) in a new Zed window.",
  keywords    = "editor cwd review git repository",
  run         = function(ctx, args) open_in_zed(ctx, true) end,
}

rex.action{
  name        = "open_directory_in_zed",
  title       = "Open Directory in Zed",
  description = "Open the focused pane's working directory in a new Zed window.",
  keywords    = "editor cwd review",
  run         = function(ctx, args) open_in_zed(ctx, false) end,
}

rex.bind("shift+cmd+e", "open_project_in_zed")
