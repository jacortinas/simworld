# fonts/

The interface is set in **PT Sans**, regular and bold. `sim.render.fonts` looks for it in
three places and takes the first that has both files:

1. this folder: `PT_Sans-Web-Regular.ttf` and `PT_Sans-Web-Bold.ttf`, from `ofl/ptsans` of
   github.com/google/fonts, unchanged, with the license beside them (`OFL.txt`, SIL Open Font
   License 1.1), which has to stay with them
2. the copy that comes with every Mac
3. the font built into libGDX, which has one size and no bold; it is stretched and only there so
   that the game can be played at all

The letters are made with FreeType at the size in pixels at which they are drawn, and made anew
when the player chooses another size of the interface or the window moves to a screen of another
density. Nothing else in the code names a font.

`resources/text-widths.edn` says how wide each letter is, so that what fits into a row can be
worked out and tested without a window (`sim.text`). Another font needs another table; a test
compares the two.
