-- Typographie française et mise en page.
-- 1. Espaces insécables devant ; : ? ! » % et après «, pour qu'aucun signe
--    ne se retrouve seul en début de ligne.
-- 2. PDF : un titre suivi d'un tableau, ou une question de quiz suivie de sa
--    réponse, restent sur la même page. L'encadré « À retenir » n'est pas coupé.
-- 3. Les encadrés « Dans l'application » se terminent par un lien vers l'app.
--    Son adresse est inscrite dans _quarto.yml (application).
--    Le PDF n'a pas ces liens : ils décaleraient les pages. L'adresse y figure
--    dans la page Bienvenue.
local insec = pandoc.Str("\u{00A0}")

local function commence(s) return s:match("^[;:?!%%]") or s:match("^»") end

function Inlines(xs)
  for i = 1, #xs do
    if xs[i].t == "Space" or xs[i].t == "SoftBreak" then
      local av, ap = xs[i - 1], xs[i + 1]
      if (ap and ap.t == "Str" and commence(ap.text)) or
         (av and av.t == "Str" and av.text:match("«$")) then
        xs[i] = insec
      end
    end
  end
  return xs
end

local function reponse(b)
  return b and b.t == "Div" and b.classes:includes("callout-tip") and b.attributes.title == "Réponse"
end

-- Une question de quiz : liste d'un seul élément suivie de sa réponse.
local function question(bs, i)
  return bs[i] and bs[i].t == "OrderedList" and #bs[i].content == 1 and reponse(bs[i + 1])
end

function Blocks(bs)
  if not quarto.doc.is_format("pdf") then return nil end
  local out = pandoc.List()
  for i, b in ipairs(bs) do
    if b.t == "Header" and b.level > 1 and bs[i + 1] and
       (bs[i + 1].t == "Table" or (bs[i + 1].t == "Header" and bs[i + 2] and bs[i + 2].t == "Table")) then
      out:insert(pandoc.RawBlock("latex", "\\needspace{15\\baselineskip}"))
    elseif b.t == "Header" and question(bs, i + 1) then
      out:insert(pandoc.RawBlock("latex", "\\needspace{11\\baselineskip}"))
    elseif question(bs, i) and not (bs[i - 1] and bs[i - 1].t == "Header") then
      out:insert(pandoc.RawBlock("latex", "\\needspace{7\\baselineskip}"))
    end
    if b.t == "Div" and b.attributes.title == "À retenir" then
      out:insert(pandoc.RawBlock("latex", "\\needspace{11\\baselineskip}"))
    end
    out:insert(b)
  end
  return out
end

function Pandoc(doc)
  local url = doc.meta.application and pandoc.utils.stringify(doc.meta.application) or ""
  if url == "" or quarto.doc.is_format("pdf") then return nil end
  return doc:walk({ Div = function(d)
    if (d.attributes.title or ""):find("Dans l’application", 1, true) then
      d.content:insert(pandoc.Para({ pandoc.Link("Ouvrir l’application", url, "", { target = "_blank" }) }))
      return d
    end
  end })
end
