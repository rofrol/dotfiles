scripts: burned-subs-scan is not selective enough on a whole film.
On A New Hope's 4K HDR remux (2026-11-09) pass 1 flagged 524 keyframes and
pass 2 gave 150 cues; only the 28 Greedo and Jabba cues were subtitles,
the other 119 were bright scenery (Death Star corridors and wall lights,
desert, the targeting computer's digits), which costs ~20 minutes of
pass-2 decoding and a long read of tiles. Idea to test: burned subtitles
of one film share one colour and size, so learn the text's luma and
stroke height from the strongest hits and keep only cues that match.
Needs a second film with burned subtitles to check it does not lose any.
