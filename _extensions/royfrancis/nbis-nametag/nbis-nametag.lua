-- prepares metadata for the typst template and warns about input that has no effect

local image_keys = { "logo-left", "logo-right", "bg-image" }
local color_keys = { "text-color", "trim-color" }

local size_keys = {
  "logo-left-height", "logo-right-height", "font-size", "leading", "paper-height",
  "paper-width", "nametag-height", "nametag-width", "text-pos-x", "text-pos-y",
  "inset", "icon-size"
}

local size_units = { "mm", "cm", "in", "pt", "em" }

local item_keys = {
  "line1", "line2", "line3", "line4", "line5", "icon",
  "logo-left", "logo-right", "bg-image", "text-color"
}

local setting_keys = {
  "info",
  "logo-left", "logo-right", "logo-left-height", "logo-right-height", "bg-image",
  "font", "font-size", "leading", "paper-height", "paper-width", "nametag-height",
  "nametag-width", "trim-color", "text-color", "text-pos-x", "text-pos-y", "inset",
  "icon-size", "fold"
}

local ignored_keys = {
  ["papersize"] = "Use 'paper-width' and 'paper-height' to set the page size.",
  ["margin"] = "Use 'paper-width' and 'paper-height' to set the page size.",
  ["mainfont"] = "Use 'font' to set the font.",
  ["fontsize"] = "Use 'font-size' to set the text size."
}

-- system fonts that are used when none of the requested fonts are found, in order of preference
local system_fonts = {
  "Carlito", "Helvetica Neue", "Arial", "Liberation Sans", "DejaVu Sans", "Noto Sans"
}

-- helpers

local function warn(message)
  quarto.log.warning("nbis-nametag: " .. message)
end

local function is_empty(value)
  return pandoc.utils.stringify(value) == ""
end

local function is_map(value)
  return pandoc.utils.type(value) == "table"
end

local function includes(list, value)
  return pandoc.List.includes(list, value)
end

-- typst code that is not escaped by pandoc
local function typst(code)
  return pandoc.Inlines({ pandoc.RawInline("typst", code) })
end

local function typst_string(text)
  return '"' .. text:gsub('[\\"]', "\\%0") .. '"'
end

-- text as written in the yaml, before it was parsed as markdown
local function source_text(value)
  local kind = pandoc.utils.type(value)
  if kind ~= "Inlines" and kind ~= "Blocks" then
    return pandoc.utils.stringify(value)
  end
  local blocks = kind == "Blocks" and value or { pandoc.Plain(value) }
  local text = pandoc.write(pandoc.Pandoc(blocks), "markdown", { wrap_text = "none" })
  return (text:gsub("%s+$", ""):gsub("\\(%W)", "%1"))
end

-- number of edits between two strings
local function edit_distance(a, b)
  local previous = {}
  for j = 0, #b do previous[j] = j end
  for i = 1, #a do
    local current = { [0] = i }
    for j = 1, #b do
      local cost = a:sub(i, i) == b:sub(j, j) and 0 or 1
      current[j] = math.min(previous[j] + 1, current[j - 1] + 1, previous[j - 1] + cost)
    end
    previous = current
  end
  return previous[#b]
end

-- name of a setting in a warning
local function label(key, suffix)
  return "'" .. key .. "'" .. (suffix or "")
end

-- images and colors, false or none removes them

local function is_none(value)
  return value == false or source_text(value) == "none"
end

local function image_value(value, name)
  if is_none(value) then
    return typst("none")
  end
  local path, alt = value, nil
  if is_map(value) then
    path, alt = value.path, value.alt
  end
  if path == nil or is_empty(path) then
    if is_map(value) then
      warn(name .. " has no 'path' and is ignored.")
    end
    return nil
  end
  local alt_code = alt ~= nil and typst_string(pandoc.utils.stringify(alt)) or "none"
  return typst("(path: " .. typst_string(source_text(path)) .. ", alt: " .. alt_code .. ")")
end

local function color_value(value, name)
  if is_none(value) then
    return typst("none")
  end
  if is_empty(value) then
    warn(name .. " is empty, using the default. Hex colors must be quoted, for example \"#2e4053\".")
    return nil
  end
  return typst(typst_string(source_text(value)))
end

-- sizes that are not valid are passed as text, so that the template stops with a message
local function size_value(value)
  local text = source_text(value)
  if text == "" then
    return nil
  end
  local number, unit = text:match("^([+-]?%d*%.?%d+)%s*(%a+)$")
  if number ~= nil and includes(size_units, unit:lower()) then
    return typst(number:gsub("^([+-]?)%.", "%10.") .. unit:lower())
  end
  -- calculations such as 1em + 2mm
  if text:match("^[%w%s%.+*/()-]+$") and text:match("%d%a+%s*[+*/-]") then
    return typst(text)
  end
  return typst(typst_string(text))
end

local function lang_value(value)
  local text = source_text(value):gsub("_", "-")
  if text:match("^%a%a%a?$") or text:match("^%a%a%a?%-[%w-]+$") then
    return pandoc.Inlines({ pandoc.Str(text) })
  end
  if text ~= "" then
    warn("'lang' must be a language code, for example sv or en-GB, and is ignored.")
  end
  return nil
end

-- content of the back side, or nothing if nametags are not folded
local function fold_value(value)
  local text = pandoc.utils.stringify(value):lower()
  if text == "blank" then
    return typst(typst_string("blank"))
  end
  if text == "mirrored" or text == "true" or text == "yes" then
    return typst(typst_string("mirrored"))
  end
  if text ~= "none" and text ~= "false" and text ~= "no" and text ~= "" then
    warn("'fold' must be none, blank or mirrored and is ignored.")
  end
  return nil
end

local function prepare(map, images, colors, suffix)
  for _, key in ipairs(images) do
    if map[key] ~= nil then map[key] = image_value(map[key], label(key, suffix)) end
  end
  for _, key in ipairs(colors) do
    if map[key] ~= nil then map[key] = color_value(map[key], label(key, suffix)) end
  end
end

-- citations, math, raw html, latex and footnotes are printed as written, other markdown is used
local function plain_markdown(value)
  local kind = pandoc.utils.type(value)
  if kind ~= "Inlines" and kind ~= "Blocks" then
    return value
  end
  return value:walk({
    Cite = function(el)
      return el.content
    end,
    Math = function(el)
      local mark = el.mathtype == "DisplayMath" and "$$" or "$"
      return pandoc.Str(mark .. el.text .. mark)
    end,
    RawInline = function(el)
      if el.format ~= "typst" then return pandoc.Str(el.text) end
    end,
    RawBlock = function(el)
      if el.format ~= "typst" then return pandoc.Plain({ pandoc.Str(el.text) }) end
    end,
    Note = function(el)
      local content = pandoc.utils.blocks_to_inlines(el.content)
      content:insert(1, pandoc.Str("^["))
      content:insert(pandoc.Str("]"))
      return content
    end
  })
end

-- nametags

local function prepare_info(info)
  local is_list = pandoc.utils.type(info) == "List"
  if info == nil or (is_list and #info == 0) or (not is_list and not is_map(info) and is_empty(info)) then
    warn("'info' is missing or empty, no nametags are created.")
    return nil
  end
  if is_map(info) then
    info = pandoc.List({ info })
  end
  if pandoc.utils.type(info) ~= "List" then
    warn("'info' must be a list of nametags.")
    return nil
  end

  local items = pandoc.List({})
  for i, item in ipairs(info) do
    local suffix = " in nametag " .. i
    if is_map(item) then
      for key, value in pairs(item) do
        if not includes(item_keys, key) then
          warn("unknown key '" .. key .. "'" .. suffix .. " is ignored.")
        elseif key:match("^line") then
          item[key] = plain_markdown(value)
        end
      end
      prepare(item, { "icon", table.unpack(image_keys) }, { "text-color" }, suffix)
      items:insert(item)
    else
      warn("nametag " .. i .. " is ignored, it must have keys such as 'line1'.")
    end
  end
  return items
end

-- fonts

-- folders that are searched for fonts, relative to the document
local font_paths = { "fonts" }

local function set_font_paths(value)
  if value == nil or is_empty(value) then return end
  local paths = pandoc.utils.type(value) == "List" and value or pandoc.List({ value })
  font_paths = paths:map(pandoc.utils.stringify)
end

-- output of the typst command in quarto, or nothing if it cannot be run
local function run_typst(args)
  if quarto.paths ~= nil and quarto.paths.typst ~= nil then
    local ran, output = pcall(pandoc.pipe, quarto.paths.typst(), args, "")
    return ran and output or nil
  end
  -- older versions of quarto do not have the path, so it is found from the path of quarto
  local folder = pandoc.path.directory(quarto.config.cli_path() or "")
  for _, name in ipairs({ "aarch64", "x86_64" }) do
    local command = pandoc.path.join({ folder, "tools", name, "typst" })
    local ran, output = pcall(pandoc.pipe, command, args, "")
    if ran then return output end
  end
end

-- lowercase names of the fonts that typst finds, or nothing if they cannot be listed
local function available_fonts()
  local args = { "fonts" }
  for _, path in ipairs(font_paths) do
    table.insert(args, "--font-path")
    table.insert(args, path)
  end
  local output = run_typst(args)
  if output == nil then return nil end
  local fonts = {}
  for name in output:gmatch("[^\r\n]+") do fonts[name:lower()] = true end
  return fonts
end

-- folder of a font in the first font folder
local function font_dir(family)
  local fonts = font_paths[1]
  if family:lower() == "lato" then
    return pandoc.path.join({ fonts, "Lato" })
  end
  local slug = family:lower():gsub("[^%w]+", "-")
  return pandoc.path.join({ fonts, "google", slug })
end

-- path of a font file in a folder, or nothing
local function font_file(dir)
  local listed, files = pcall(pandoc.system.list_directory, dir)
  for _, file in ipairs(listed and files or {}) do
    if file:lower():match("%.[ot]tf$") then
      return pandoc.path.join({ dir, file })
    end
  end
end

-- download a font from google fonts to the font folder
local function download_font(family)
  local dir = font_dir(family)
  if font_file(dir) ~= nil then
    return
  end

  local name = family:gsub("[^%w ]", function(c) return ("%%%02X"):format(c:byte()) end):gsub(" ", "+")
  local url = "https://fonts.googleapis.com/css?family=" .. name ..
    ":400,400i,600,600i,700,700i" ..
    "&subset=latin,latin-ext,cyrillic,cyrillic-ext,greek,greek-ext,vietnamese"

  -- all files are fetched before any is saved, so that a partial font is never cached
  local fonts = {}
  local fetched = pcall(function()
    local _, css = pandoc.mediabag.fetch(url)
    for font_url in css:gmatch("url%((https://[^)]+%.[ot]tf)%)") do
      local _, data = pandoc.mediabag.fetch(font_url)
      table.insert(fonts, { name = font_url:match("[^/]+$"), data = data })
    end
  end)
  if not fetched or #fonts == 0 then
    warn("font '" .. family .. "' was not downloaded from Google Fonts. " ..
      "Check the spelling, capital letters and internet connection. " ..
      "Another font is used if it is not installed.")
    return
  end

  local saved = pcall(function()
    pandoc.system.make_directory(dir, true)
    for _, font in ipairs(fonts) do
      local file = assert(io.open(pandoc.path.join({ dir, font.name }), "wb"))
      file:write(font.data)
      file:close()
    end
  end)
  if not saved then
    warn("font '" .. family .. "' could not be saved to '" .. dir .. "'.")
  end
end

-- function that tests if a font file has a character, reads formats 4 and 12 of the cmap table
local function character_test(path)
  local file = assert(io.open(path, "rb"))
  local data = file:read("a")
  file:close()
  -- positions start at zero as in the font specification
  local function read(format, position)
    return string.unpack(">" .. format, data, position + 1)
  end

  local cmap
  for i = 0, read("I2", 4) - 1 do
    local tag, _, offset = read("c4I4I4", 12 + 16 * i)
    if tag == "cmap" then cmap = offset end
  end

  local tables = {}
  for i = 0, read("I2", cmap + 2) - 1 do
    local start = cmap + read("I4", cmap + 4 + 8 * i + 4)
    tables[read("I2", start)] = start
  end

  local function in_groups(start, code)
    for i = 0, read("I4", start + 12) - 1 do
      local first, last = read("I4I4", start + 16 + 12 * i)
      if code >= first and code <= last then return true end
    end
    return false
  end

  local function in_segments(start, code)
    local size = read("I2", start + 6)
    for position = start + 14, start + 12 + size, 2 do
      if code <= read("I2", position) then
        local first = read("I2", position + size + 2)
        local delta = read("I2", position + 2 * size + 2)
        local range_position = position + 3 * size + 2
        local range = read("I2", range_position)
        if code < first then return false end
        local glyph = code
        if range > 0 then
          glyph = read("I2", range_position + range + 2 * (code - first))
          if glyph == 0 then return false end
        end
        return (glyph + delta) % 65536 ~= 0
      end
    end
    return false
  end

  return function(code)
    if tables[12] ~= nil then return in_groups(tables[12], code) end
    return tables[4] ~= nil and code < 65535 and in_segments(tables[4], code)
  end
end

-- characters beyond ascii in the lines of all nametags, without marks that are not visible
local function special_characters(items)
  local text = {}
  for _, item in ipairs(items) do
    for key, value in pairs(item) do
      if key:match("^line") then
        table.insert(text, pandoc.utils.stringify(value))
        local kind = pandoc.utils.type(value)
        if kind == "Inlines" or kind == "Blocks" then
          value:walk({
            RawInline = function(el)
              local decoded = el.text:gsub("\\u{(%x+)}", function(hex) return utf8.char(tonumber(hex, 16)) end)
              table.insert(text, decoded)
            end
          })
        end
      end
    end
  end

  local found, seen = {}, {}
  for _, code in utf8.codes(table.concat(text)) do
    local hidden = (code >= 0x2000 and code <= 0x200F) or (code >= 0x2028 and code <= 0x202F) or
      (code >= 0x2060 and code <= 0x206F) or (code >= 0xFE00 and code <= 0xFE0F) or code == 0xFEFF
    if code > 0xA0 and not hidden and not seen[code] then
      seen[code] = true
      table.insert(found, code)
    end
  end
  return found
end

-- only fonts in the font folder can be checked
local function check_characters(items, families)
  local missing = special_characters(items)
  for _, family in ipairs(families) do
    if #missing == 0 then return end
    local path = font_file(font_dir(family))
    if path == nil then return end
    local checked, has_character = pcall(character_test, path)
    if not checked then return end
    missing = pandoc.List.filter(missing, function(code) return not has_character(code) end)
  end
  if #missing == 0 then return end

  local shown = {}
  for i = 1, math.min(#missing, 20) do shown[i] = utf8.char(missing[i]) end
  warn("characters not in the font: " .. table.concat(shown, " ") .. (#missing > 20 and " and more" or "") ..
    ". They are printed as boxes if no installed font has them. Add a font that has them to 'font'.")
end

-- requested fonts, followed by lato or a system font. fonts that are not installed are downloaded
local function font_value(value)
  local families = pandoc.List({})
  for _, item in ipairs(pandoc.utils.type(value) == "List" and value or { value }) do
    local family = source_text(item)
    if family ~= "" then families:insert(family) end
  end

  local available = available_fonts()
  local downloaded = false
  for _, family in ipairs(families) do
    if family:lower() ~= "lato" and not (available ~= nil and available[family:lower()]) then
      download_font(family)
      downloaded = true
    end
  end
  if not families:find_if(function(family) return family:lower() == "lato" end) then
    families:insert("Lato")
  end

  if downloaded then available = available_fonts() end
  if available == nil then return families .. system_fonts end
  local found = families:filter(function(family) return available[family:lower()] end)
  if #found > 0 then return found end
  for _, family in ipairs(system_fonts) do
    if available[family:lower()] then
      warn("font not found: " .. table.concat(families, ", ") .. ". Using " .. family .. ".")
      return pandoc.List({ family })
    end
  end
  return families
end

local function check_settings(meta)
  for key, advice in pairs(ignored_keys) do
    if meta[key] ~= nil then
      warn("'" .. key .. "' is ignored. " .. advice)
    end
  end

  for key, _ in pairs(meta) do
    if not includes(setting_keys, key) and ignored_keys[key] == nil then
      for _, setting in ipairs(setting_keys) do
        -- options of quarto such as fig-height can be similar, but start with another letter
        local same_start = key:sub(1, 1):lower() == setting:sub(1, 1)
        if same_start and edit_distance(key:lower(), setting) <= math.min(2, #setting // 4) then
          warn("unknown setting '" .. key .. "' is ignored. Did you mean '" .. setting .. "'?")
          break
        end
      end
    end
  end
end

local function has_content(blocks)
  local found = false
  for _, block in ipairs(blocks) do
    found = found or not is_empty(block)
  end
  blocks:walk({ Image = function() found = true end })
  return found
end

function Pandoc(doc)
  local meta = doc.meta

  check_settings(meta)
  if has_content(doc.blocks) then
    warn("text below the YAML header is ignored. Nametags are created from 'info'.")
  end

  meta.info = prepare_info(meta.info)
  prepare(meta, image_keys, color_keys)
  if meta.fold ~= nil then
    meta.fold = fold_value(meta.fold)
  end

  for _, key in ipairs(size_keys) do
    if meta[key] ~= nil then meta[key] = size_value(meta[key]) end
  end
  if meta.lang ~= nil then
    meta.lang = lang_value(meta.lang)
  end

  if meta.title ~= nil then
    meta.title = plain_markdown(meta.title)
  end

  set_font_paths(meta["font-paths"])
  local families = font_value(meta.font or "")
  -- the last comma makes an array of a single font
  meta.font = typst("(" .. table.concat(families:map(typst_string), ", ") .. ",)")
  check_characters(meta.info or {}, families)

  doc.meta = meta
  return doc
end
