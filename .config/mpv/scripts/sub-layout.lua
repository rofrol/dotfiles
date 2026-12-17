-- One key cycles the positions of the primary and secondary subtitles.
local mp = require "mp"

local LAYOUTS = {
    { name = "secondary at the top, primary at the bottom", primary = 100, secondary = 0 },
    { name = "both at the bottom, secondary above primary", primary = 100, secondary = 85 },
    { name = "both at the top, secondary above primary", primary = 12, secondary = 0 },
}

mp.add_key_binding(nil, "cycle", function()
    local primary = mp.get_property_number("sub-pos")
    local secondary = mp.get_property_number("secondary-sub-pos")
    -- Read the current layout from mpv, which also restores it per file.
    local current = 0
    for i, l in ipairs(LAYOUTS) do
        if l.primary == primary and l.secondary == secondary then current = i end
    end
    local next_layout = LAYOUTS[current % #LAYOUTS + 1]
    mp.set_property_number("sub-pos", next_layout.primary)
    mp.set_property_number("secondary-sub-pos", next_layout.secondary)
    mp.osd_message("Subtitles: " .. next_layout.name)
end)
