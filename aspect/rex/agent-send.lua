-- "Send Excerpt to Agent…": pastes a few lines of the focused pane's text into
-- a coding agent's prompt (in any pane, including the focused one), with
-- enough context for the agent to look at the pane itself.
--
-- Rex can't read the app's selection (it lives in the client, not in the
-- terminal state `format` returns), and copying would clobber the clipboard,
-- so the excerpt is chosen in the palette instead: its first line, then its
-- last, each from a list that filters as you type. What a filter matches is
-- visible before choosing, so an imprecise one costs a retry in the palette
-- rather than a draft to clean up.

-- Program name -> how to show it. The same detection codiff's
-- Rex integration uses.
local agents = {
  pi = "Pi",
  claude = "Claude Code",
  codex = "Codex",
  opencode = "OpenCode",
  agy = "Antigravity",
}

local MAX_CAPTURE = 4 * 1024 * 1024 -- bytes of scrollback to read at most
local MAX_ITEMS = 2000 -- rex.ui.pick's limit
local MAX_RANGE = 200 -- lines an excerpt may span

local must = pane.must

-- The pane's text, with soft-wrapped lines joined, as a list of lines. Large
-- captures come back in parts, continued with blob_read.
local function capture(block_id)
  local r = pane.call(block_id, "format",
    { format = "text", trim = true, unwrap = true, max_bytes = MAX_CAPTURE })
  local chunks, offset = { r.content or "" }, #(r.content or "")
  while r.id ~= nil and not r.eof and offset < MAX_CAPTURE do
    r = pane.call(block_id, "blob_read", { id = r.id, offset = offset })
    chunks[#chunks + 1] = r.data or ""
    offset = offset + #(r.data or "")
  end
  local text = table.concat(chunks):gsub("\r", "")
  local lines = {}
  for line in (text .. "\n"):gmatch("(.-)\n") do lines[#lines + 1] = line end
  while #lines > 0 and lines[#lines]:match("^%s*$") do lines[#lines] = nil end
  return lines, text
end

-- Non-blank lines from..to as picker items, newest first when `reverse`.
local function line_items(lines, from, to, reverse)
  local items = {}
  local first, last, step = from, to, 1
  if reverse then first, last, step = to, from, -1 end
  for i = first, last, step do
    if not lines[i]:match("^%s*$") then
      items[#items + 1] = { id = tostring(i), title = lines[i], detail = "L" .. i }
      if #items >= MAX_ITEMS then break end
    end
  end
  return items
end

-- Asks for the excerpt's first line, then its last line from a list that
-- starts at the first (so Enter twice sends one line). Both lists filter as
-- the person types. Returns first, last line, or nil when they cancel.
local function choose_range(lines, alternate)
  -- Shell scrollback reads best newest-first; a full-screen program's
  -- screen reads top to bottom.
  local from = alternate and 1 or math.max(1, #lines - MAX_ITEMS + 1)
  local first = rex.ui.pick{
    title = "Excerpt: first line",
    placeholder = "Filter lines",
    items = line_items(lines, from, #lines, not alternate),
  }
  if first == nil then return nil end
  first = tonumber(first)
  local last = rex.ui.pick{
    title = "Excerpt: last line",
    placeholder = "Filter lines",
    items = line_items(lines, first, math.min(#lines, first + MAX_RANGE - 1), false),
  }
  if last == nil then return nil end
  return first, tonumber(last)
end

-- The agent running in the pane and its cwd. While an agent runs a tool
-- command (or the pane is in a subshell it started), the foreground is that
-- command, so the agent is looked for among its ancestors too.
local function agent_in(block_id)
  local ok, proc = pcall(pane.call, block_id, "process")
  if not ok then return nil end
  local chain = { proc.foreground }
  for _, p in ipairs(proc.ancestors or {}) do chain[#chain + 1] = p end
  for _, p in ipairs(chain) do
    local agent = agents[pane.program(p) or ""]
    if agent then return agent, p.cwd end
  end
  return nil
end

-- The agent pane to paste into: the only one in the session, or the one the
-- person picks when there are several. Never guesses between them.
local function choose_agent(source)
  local view = must(rex.session.view{})
  local window_label = {}
  for _, w in ipairs(view.windows or {}) do window_label[w.window_id] = w.label end

  local found = {}
  for _, b in ipairs(must(rex.session.list_blocks{}).blocks or {}) do
    -- The source pane counts too: quoting an agent's own output back to it
    -- is a common use. It is listed first, as the likeliest target.
    if b.creator_name == pane.TERMINAL then
      local agent, cwd = agent_in(b.block_id)
      if agent then
        local item = {
          id = b.block_id,
          title = agent .. (b.label and b.label ~= "shell" and (" · " .. b.label) or ""),
          subtitle = cwd,
          detail = b.block_id == source and "this pane" or window_label[b.window_id],
        }
        if b.block_id == source then
          table.insert(found, 1, item)
        else
          found[#found + 1] = item
        end
      end
    end
  end
  if #found == 0 then error("no coding agent is running in this session", 0) end
  if #found == 1 then return found[1].id end
  return rex.ui.pick{ title = "Send excerpt to which agent?", items = found }
end

-- Keeps the exact capture the line numbers refer to, since a full-screen
-- program's screen changes as soon as it scrolls. Only for local sessions:
-- this Lua runs on the Mac, where an agent on a remote host can't read it.
local function save_snapshot(ctx, text)
  if ctx.server then return nil end
  local dir = (os.getenv("TMPDIR") or "/tmp"):gsub("/$", "") .. "/rex-excerpts"
  local made = rex.exec({ "mkdir", "-p", dir })
  if not (made and made.ok) then return nil end
  local path = dir .. "/" .. ctx.block_id:gsub("^block:", "") .. "-" .. os.time() .. ".txt"
  local f = io.open(path, "w")
  if not f then return nil end
  f:write(text)
  f:close()
  return path
end

-- A fence longer than any run of backticks in the excerpt.
local function fence_for(body)
  local longest = 2
  for run in body:gmatch("`+") do longest = math.max(longest, #run) end
  return string.rep("`", longest + 1)
end

-- Pastes each of `parts` as its own bracketed paste, in order. Agents collapse a large paste into a marker (pi:
-- more than 10 lines or 1000 characters becomes "[paste #1 +N lines]"), so
-- the parts are split where that matters: the short header stays readable,
-- and the trailing newlines stay real lines for the person to type on rather
-- than being hidden inside the marker.
local function paste(block_id, parts)
  -- Without bracketed paste, each newline would submit a line on its own.
  if not pane.modes(block_id).bracketed_paste then
    error("the agent's terminal doesn't accept pastes right now", 0)
  end
  for _, text in ipairs(parts) do
    -- Control characters (e.g. ESC) could end the paste early; keep only
    -- newlines and tabs.
    text = text:gsub("[%c]", function(c) return (c == "\n" or c == "\t") and c or "" end)
    -- Separate writes, so a program that reads one paste per input chunk
    -- sees each on its own; the terminal queues them in order.
    pane.call(block_id, "write", { data = "\27[200~" .. text .. "\27[201~" })
  end
end

rex.action{
  name = "send_excerpt_to_agent",
  title = "Send Excerpt to Agent…",
  description = "Paste lines from the focused pane into a coding agent's prompt, with context.",
  keywords = "agent pi claude codex excerpt selection lines send paste",
  run = function(ctx, args)
    if not ctx.block_id then error("no focused pane", 0) end
    local source = ctx.block_id

    local alternate = false
    for name in pairs(pane.modes(source)) do
      if name:match("^alt_screen") then alternate = true end
    end
    local lines, text = capture(source)
    if #lines == 0 then error("the pane has no text", 0) end

    local first, last = choose_range(lines, alternate)
    if first == nil then return end
    local target = choose_agent(source)
    if target == nil then return end

    local program = pane.program(pane.foreground(source)) or "?"
    local cwd = pane.cwd(source)
    local snapshot = save_snapshot(ctx, text)

    local body = table.concat(lines, "\n", first, last)
    local fence = fence_for(body)
    local where = first == last and ("line " .. first) or ("lines " .. first .. "–" .. last)
    local header = {
      "Excerpt from Rex pane " .. source .. " (" .. program
        .. (cwd and (", cwd " .. cwd) or "") .. "), " .. where
        .. " of its text capture" .. (alternate and " (a full-screen program's screen)" or "") .. ".",
    }
    if snapshot then header[#header + 1] = "Snapshot of that capture: " .. snapshot end
    header[#header + 1] = "Live view: `rex capture -b " .. source .. " --trim`"

    -- The trailing blank line leaves the cursor on an empty line, ready for
    -- the person to say what they want done with the excerpt.
    paste(target, {
      table.concat(header, "\n") .. "\n\n",
      fence .. "\n" .. body .. "\n" .. fence,
      "\n\n",
    })
    must(rex.session.focus_block{ block_id = target })
  end,
}

rex.bind("shift+cmd+a", "send_excerpt_to_agent")
