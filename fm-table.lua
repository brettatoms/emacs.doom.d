-- Render a document's YAML frontmatter as a 2-column table at the top.
function Pandoc(doc)
  local m = doc.meta
  if not m or not next(m) then return doc end
  local order = {"name", "status", "created", "completed", "description"}
  local seen, rows = {}, {}
  local function add(k)
    if m[k] ~= nil and not seen[k] then
      seen[k] = true
      rows[#rows+1] = pandoc.Row({
        pandoc.Cell({pandoc.Plain(pandoc.Strong(k))}),
        pandoc.Cell({pandoc.Plain(pandoc.utils.stringify(m[k]))}),
      })
    end
  end
  for _, k in ipairs(order) do add(k) end
  for k, _ in pairs(m) do add(tostring(k)) end
  local tbl = pandoc.Table(
    {long = {}, short = {}},
    {{pandoc.AlignDefault, nil}, {pandoc.AlignDefault, nil}},
    pandoc.TableHead({}),
    {pandoc.TableBody(rows)},
    pandoc.TableFoot({}))
  table.insert(doc.blocks, 1, tbl)
  return doc
end
