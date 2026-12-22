-- Blog pages (blog/, es/blog/ and every post in blog/<slug>/).
-- The blog is not part of the desktop: a plain page, made for reading.
-- This filter adds the bar at the top of the page and puts the content in one
-- centred column (<main class="blog">):
--   listing pages:  title "blog", then the list made by Quarto (blog/listing.ejs)
--   posts:          title, date and tags, the text, footnotes, "← all posts"
-- It is switched on for those pages by blog/_metadata.yml and
-- es/blog/_metadata.yml.
--
-- The texts of the blog live here, not in content/strings.yml, because Lua
-- cannot read YAML files on its own.

local T = {
  en = { desktop = "← desktop", blog = "blog", back = "← all posts", other = "español",
         other_lang = "es", in_other = "in Spanish", translation = "versión en español",
         months = { "January", "February", "March", "April", "May", "June", "July",
                    "August", "September", "October", "November", "December" } },
  es = { desktop = "← escritorio", blog = "blog", back = "← todas las entradas", other = "english",
         other_lang = "en", in_other = "en inglés", translation = "English version",
         months = { "enero", "febrero", "marzo", "abril", "mayo", "junio", "julio",
                    "agosto", "septiembre", "octubre", "noviembre", "diciembre" } },
}
-- URLs of each language, relative to the root of the site.
local HOME = { en = "", es = "es/" }
local DESK = { en = "now/", es = "es/ahora/" }
local BLOG = { en = "blog/", es = "es/blog/" }

local SEP = '<span class="sep" aria-hidden="true"></span>'

local function esc(s)
  return (s:gsub("&", "&amp;"):gsub("<", "&lt;"):gsub(">", "&gt;"):gsub('"', "&quot;"))
end
local function str(x) return x and pandoc.utils.stringify(x) or "" end

-- "2026-12-10" -> "10 diciembre 2026" / "10 December 2026", as in the rest of the site.
local function date_long(d, lang)
  local y, m, day = d:match("^(%d%d%d%d)-(%d%d)-(%d%d)")
  if not y then return d end
  return tonumber(day) .. " " .. T[lang].months[tonumber(m)] .. " " .. y
end

-- Footnotes. Pandoc would put them at the very end of the page, outside the
-- window, so they are numbered here and listed at the end of the post.
local function footnotes(blocks)
  local notes = {}
  blocks = pandoc.Blocks(blocks):walk({
    Note = function(n)
      table.insert(notes, n.content)
      local i = #notes
      return pandoc.RawInline("html", '<sup><a id="fnref' .. i .. '" class="footnote-ref" href="#fn' .. i
        .. '" role="doc-noteref">' .. i .. '</a></sup>')
    end })
  if #notes == 0 then return blocks end
  table.insert(blocks, pandoc.RawBlock("html", '<section class="footnotes" role="doc-endnotes"><ol>'))
  for i, content in ipairs(notes) do
    table.insert(blocks, pandoc.RawBlock("html", '<li id="fn' .. i .. '">'))
    blocks:extend(content)
    table.insert(blocks, pandoc.RawBlock("html", '<a href="#fnref' .. i .. '" class="footnote-back" role="doc-backlink">↩</a></li>'))
  end
  table.insert(blocks, pandoc.RawBlock("html", "</ol></section>"))
  return blocks
end

function Pandoc(doc)
  local meta = doc.meta
  local lang = str(meta.lang)
  if lang ~= "es" then lang = "en" end
  local t = T[lang]
  local root = quarto.project.offset .. "/"
  if root == "./" then root = "" end
  local is_listing = meta.listing ~= nil

  -- The language link: the translation of the post if there is one,
  -- otherwise the blog in the other language.
  local other = root .. BLOG[t.other_lang]
  if meta.translation then other = root .. "blog/" .. str(meta.translation) .. "/" end

  local bar = table.concat({
    '<header class="blog-bar">',
    '<a class="name" href="', root .. HOME[lang], '">Riva Quiroga</a>',
    '<a href="', root .. DESK[lang], '">', esc(t.desktop), '</a>',
    '<a href="', root .. BLOG[lang], '">', esc(t.blog), '</a>',
    '<a href="', root, 'blog/index.xml">RSS</a>',
    '<a class="lang-switch" href="', other, '" hreflang="', t.other_lang, '">', esc(t.other), '</a>',
    '</header>' })

  local head, foot
  if is_listing then
    head = '<h1 class="blog-title">' .. esc(t.blog) .. '</h1>'
    foot = ""
  else
    local parts = { esc(date_long(str(meta.date), lang)) }
    if meta.categories then
      for _, c in ipairs(meta.categories) do table.insert(parts, esc(str(c))) end
    end
    head = '<h1 class="blog-title">' .. esc(str(meta.title)) .. '</h1><p class="item-meta">'
      .. table.concat(parts, SEP) .. '</p>'
    foot = '<p class="post-back"><a href="' .. root .. BLOG[lang] .. '">' .. esc(t.back) .. '</a>'
    if meta.translation then
      foot = foot .. SEP .. '<a href="' .. other .. '" hreflang="' .. t.other_lang .. '">' .. esc(t.translation) .. '</a>'
    end
    foot = foot .. '</p>'
  end

  local body = { pandoc.RawBlock("html", head) }
  for _, b in ipairs(footnotes(doc.blocks)) do table.insert(body, b) end
  table.insert(body, pandoc.RawBlock("html", foot))

  doc.blocks = {
    pandoc.RawBlock("html", bar),
    pandoc.Div(body, pandoc.Attr("", { "blog", is_listing and "is-listing" or "is-post" }, { role = "main" })),
  }
  return doc
end
