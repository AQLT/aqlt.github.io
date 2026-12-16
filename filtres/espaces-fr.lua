--[[
Espaces insécables de la typographie française.

Remplace l'espace ordinaire :
  - avant « : » par une espace insécable (U+00A0) ;
  - avant « ; ! ? » et « » » par une espace fine insécable (U+202F) ;
  - après « « » par une espace fine insécable (U+202F).

Le filtre ne fait rien si la langue du document (`lang`) n'est pas le
français. Il ne touche ni au code ni aux URL : seules les espaces entre deux
mots sont modifiées (« 12:30 » ou « http:// » restent inchangés). Les espaces
déjà insécables sont conservées.
]]

local NBSP = "\u{00A0}"
local NNBSP = "\u{202F}"

-- Espace à insérer avant un signe de ponctuation, ou nil.
local function espace_avant(texte)
  if texte:find("^:") then
    return NBSP
  elseif texte:find("^[;!?]") or texte:find("^»") then
    return NNBSP
  end
  return nil
end

local function est_espace(el)
  return el and (el.t == "Space" or el.t == "SoftBreak")
end

local function corriger(inlines)
  local res = pandoc.List()
  local i = 1
  while i <= #inlines do
    local el = inlines[i]
    local suivant = inlines[i + 1]
    if est_espace(el) and suivant and suivant.t == "Str"
        and espace_avant(suivant.text) then
      -- « mot : » : l'espace est fusionnée avec la ponctuation
      res:insert(pandoc.Str(espace_avant(suivant.text) .. suivant.text))
      i = i + 2
    elseif el.t == "Str" and el.text:find("«$") and est_espace(suivant) then
      -- « « mot » : l'espace est fusionnée avec le guillemet
      res:insert(pandoc.Str(el.text .. NNBSP))
      i = i + 2
    else
      res:insert(el)
      i = i + 1
    end
  end
  return res
end

function Pandoc(doc)
  local lang = doc.meta.lang and pandoc.utils.stringify(doc.meta.lang) or ""
  if not lang:lower():find("^fr") then
    return nil
  end
  return doc:walk({ Inlines = corriger })
end
