--[[
promote_headings.lua - pandoc filter used by build_manual.sh.

most section titles in the handbook are bold body text rather than Word Heading styles, so pandoc
reads them as ordinary paragraphs & they never reach the table of contents. this .lua file promotes them to
real headings based on how they are numbered, so the contents page matches the documents actual
structure without anyone having to restyle the Word file.

if a title is ever promoted to the wrong level, fix it here rather than in Word - Word remains the
master for the CONTENT, this file controls the heading STRUCTURE.
--]]

local rules = {
  { pattern = "^Part %u+[:%.]",                    level = 1 },  
  { pattern = "^Step %d+[:%.]",                    level = 2 },  
  { pattern = "^%d+%a%.",                          level = 3 },  
  { pattern = "^The VibReport Input Files at a Glance", level = 2 },
}


local used_ids = {}
local function make_id(text)
  local s = text:lower()
  s = s:gsub("^[^%a]+", "")
  s = s:gsub("[^%w_%-%.%s]", "")
  s = s:gsub("%s+", "-")
  if s == "" then s = "section" end
  local base, n = s, 1
  while used_ids[s] do s = base .. "-" .. n; n = n + 1 end
  used_ids[s] = true
  return s
end


local function sole_strong(inlines)
  local found = nil
  for _, il in ipairs(inlines) do
    if il.t == "Strong" then
      if found then return nil end
      found = il
    elseif il.t ~= "Space" and il.t ~= "SoftBreak" then
      return nil
    end
  end
  return found
end

function Para(el)
  local strong = sole_strong(el.content)
  if not strong then return nil end
  local text = pandoc.utils.stringify(strong.content)
  for _, rule in ipairs(rules) do
    if text:match(rule.pattern) then
      return pandoc.Header(rule.level, strong.content, pandoc.Attr(make_id(text), {}, {}))
    end
  end
  return nil
end


local seen_images = 0
function Image(el)
  local alt = pandoc.utils.stringify(el.caption)
  if alt:match("AI%-generated") or alt:match("may be incorrect") then
    el.caption = {}
    el.attributes["alt"] = nil
  end
  seen_images = seen_images + 1
  if seen_images == 1 then
    el.classes:insert("cover-logo")
  end
  return el
end

function Header(el)
  if pandoc.utils.stringify(el.content):match("^%s*$") then return {} end
  local strong = sole_strong(el.content)
  if strong then el.content = strong.content end
  return el
end
