-- https://github.com/jgm/pandoc-website/pull/50
-- Adds anchor links to headings with IDs.
function Header (h)
  if h.identifier ~= '' then
    -- an empty link to this header
    local anchor_link = pandoc.Link(
      '§',                 -- content
      '#' .. h.identifier, -- href
      '',                  -- title
      {class = 'anchor', ['aria-hidden'] = 'true'} -- attributes
    )
    h.content:insert(1, anchor_link)
    return h
  end
end

-- Adds pilcrow anchor links to top-level paragraphs given IDs by elem-ids.lua.
-- Paragraphs in lists, block quotes, and footnotes are skipped, as the margin
-- there is taken by bullets, numbers, and borders.
local function para_anchors (blocks)
  return blocks:map(function (b)
    if b.t == 'Div' then
      b.content = para_anchors(b.content)
    elseif b.t == 'Para' then
      local span = b.content[1]
      if #b.content == 1 and span.t == 'Span' and span.identifier ~= '' then
        span.content:insert(1, pandoc.Link(
          '¶',
          '#' .. span.identifier,
          '',
          {class = 'anchor para-anchor', ['aria-hidden'] = 'true'}
        ))
      end
    end
    return b
  end)
end

function Pandoc (doc)
  doc.blocks = para_anchors(doc.blocks)
  return doc
end
