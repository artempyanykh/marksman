-- Drives marksman through Neovim's built-in LSP client for EditorTests.fs, which
-- describes the operations and how they are passed. Run as:
--   nvim --headless -u NONE -c "luafile neovim.lua"
--
-- The operation runs as a coroutine on Neovim's main loop rather than as a script
-- (`nvim -l`), because only the main loop processes typed keys and the completion menu.

local request = vim.split(os.getenv("MARKSMAN_E2E_OPERATION"), "\n")
local operation, file = request[1], request[2]
local timeout_ms = 30000

local run

local function wait_for(what, condition)
  local deadline = vim.uv.now() + timeout_ms

  while not condition() do
    if vim.uv.now() > deadline then
      error("Timed out waiting for " .. what)
    end

    vim.defer_fn(function()
      run()
    end, 20)

    coroutine.yield()
  end
end

local function write_output(lines)
  vim.fn.writefile(lines, os.getenv("MARKSMAN_E2E_OUTPUT"))
end

-- Positions come zero-based, as in the protocol; the sample notes are ASCII.
local function move_cursor(line, character)
  vim.api.nvim_win_set_cursor(0, { tonumber(line) + 1, tonumber(character) })
end

local buffer, client_id

local function open_note()
  vim.o.swapfile = false
  vim.o.hidden = true
  vim.cmd.edit(vim.fn.fnameescape(file))
  vim.bo.filetype = "markdown"
  buffer = vim.api.nvim_get_current_buf()

  client_id = vim.lsp.start({
    name = "marksman",
    cmd = { os.getenv("MARKSMAN_E2E_BINARY"), "server" },
    root_dir = vim.fs.dirname(file),
  })

  if not client_id then
    error("Neovim could not start marksman")
  end

  wait_for("marksman to initialize", function()
    local client = vim.lsp.get_client_by_id(client_id)
    return client ~= nil and client.initialized
  end)
end

local operations = {}

function operations.diagnostics()
  wait_for("diagnostics", function()
    return #vim.diagnostic.get(buffer) > 0
  end)

  write_output(vim.tbl_map(function(diagnostic)
    return diagnostic.message
  end, vim.diagnostic.get(buffer)))
end

function operations.definition(line, character)
  move_cursor(line, character)
  local start = vim.api.nvim_win_get_cursor(0)
  vim.lsp.buf.definition()

  wait_for("the cursor to move to the definition", function()
    local cursor = vim.api.nvim_win_get_cursor(0)
    return vim.api.nvim_get_current_buf() ~= buffer
      or cursor[1] ~= start[1]
      or cursor[2] ~= start[2]
  end)

  local name = vim.fs.basename(vim.api.nvim_buf_get_name(0))
  write_output({ name .. ":" .. (vim.api.nvim_win_get_cursor(0)[1] - 1) })
end

function operations.rename(line, character, new_name)
  move_cursor(line, character)
  vim.lsp.buf.rename(new_name)

  wait_for("the rename to change the note", function()
    return vim.bo[buffer].modified
  end)

  vim.cmd("silent wall")
end

function operations.complete(typed)
  -- Show the menu even for a single candidate, so that accepting is always a step
  vim.o.completeopt = "menuone,noselect"
  vim.lsp.completion.enable(true, client_id, buffer, { autotrigger = false })
  vim.api.nvim_buf_set_lines(buffer, -1, -1, true, { "" })
  move_cursor(vim.api.nvim_buf_line_count(buffer) - 1, 0)
  vim.api.nvim_feedkeys("A" .. typed, "n", false)

  wait_for("the text to be typed", function()
    return vim.api.nvim_get_current_line() == typed
  end)

  vim.lsp.completion.get()

  wait_for("the completion menu", function()
    return vim.fn.pumvisible() == 1
  end)

  local accept_first = vim.api.nvim_replace_termcodes("<C-n><C-y><Esc>", true, false, true)
  vim.api.nvim_feedkeys(accept_first, "n", false)

  wait_for("the candidate to be accepted", function()
    return vim.api.nvim_get_mode().mode == "n"
  end)

  vim.cmd("silent write")
end

local main = coroutine.create(function()
  if not operations[operation] then
    error("Unknown operation: " .. tostring(operation))
  end

  open_note()
  operations[operation](unpack(request, 3))
end)

run = function()
  local ok, message = coroutine.resume(main)

  if not ok then
    io.stderr:write(tostring(message) .. "\n")
    vim.cmd("cquit 1")
  elseif coroutine.status(main) == "dead" then
    vim.cmd("qall!")
  end
end

vim.schedule(run)
