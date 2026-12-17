-- One key cycles the positions of the primary and secondary subtitles.
local mp = require "mp"

-- Percent of the screen height: one line of text (sub-font-size 34 of 720),
-- the margin mpv keeps at the edges, and the gap between the two tracks as it
-- is in the bottom layout.
local LINE, MARGIN, GAP = 4.7, 3, 4.5

local LAYOUTS = {
    { name = "secondary at the top, primary at the bottom", primary = 100, secondary = 0 },
    { name = "both at the bottom, secondary above primary", primary = 100, secondary = 85 },
    { name = "both at the top, secondary above primary", secondary = 0, stacked = true },
}

-- At the top the primary subtitle hangs below the secondary one, so its
-- position (that of its bottom edge) depends on the line counts of both.
local function lines(property)
    local text = mp.get_property(property, "")
    if text == "" then return nil end
    local _, breaks = text:gsub("\n", "")
    return breaks + 1
end

-- mpv restores the positions per file, so the layout is read back from them.
local function current()
    local primary = mp.get_property_number("sub-pos")
    local secondary = mp.get_property_number("secondary-sub-pos")
    if secondary == 85 and primary == 100 then return 2 end
    if secondary == 0 and primary == 100 then return 1 end
    if secondary == 0 and primary < 50 then return 3 end
    return 0
end

local function stack()
    local primary = lines("sub-text")
    local secondary = lines("secondary-sub-text")
    -- With one of them off screen there is nothing to keep apart.
    if not (primary and secondary) then return end
    mp.set_property_number("sub-pos", 2 * MARGIN + GAP + LINE * (primary + secondary))
end

mp.observe_property("sub-text", "string", function() if current() == 3 then stack() end end)
mp.observe_property("secondary-sub-text", "string", function() if current() == 3 then stack() end end)

mp.add_key_binding(nil, "cycle", function()
    local next_index = current() % #LAYOUTS + 1
    local layout = LAYOUTS[next_index]
    mp.set_property_number("secondary-sub-pos", layout.secondary)
    mp.set_property_number("sub-pos", layout.primary or 2 * MARGIN + GAP + 2 * LINE)
    if layout.stacked then stack() end
    mp.osd_message("Subtitles: " .. layout.name)
end)
