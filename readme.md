# Fire Emblem Character Creator v3

Created originally by TheFlyingMinotaur! (v1)

Art resources provided by Iscaneus!

Updated by BaconMaster120! (v2)

Converted to Scala and updated again by Vale the Violet Mote (v3)

Using Blade's FE Hair & Skin Palettes!

v3 Changelog:
- Rewritten in Scala 
- Piece Scaling
- Piece Rotation
- Piece Offsets reworked to always cover full area
- Piece Dropdowns reworked to show just the necessary info, and sorted alphabetically
- Piece Select-By-Preview rights-side panel
- Piece Border Color Selection
- Prefab color panels (with unique one for skin)
- Full display of palettes' shades
- Full control over each shade in a palette
- Prefab Palettes (again with unique for skin)
- "Anti-Aliasing" of where the hair meets the face
- Unique colors in use counter
- Export of GBA compatible size png
- Saving & Loading


v3.2.0 Changelog:
- Load button now offers a filepicker that looks for .fecc files. 
- AntiAlias is now a persistent toggle, only shades downward, never overwrites upper layers, and its two colors are selectable
- Sliders have editable number fields with -/+ buttons
- Added horizontal piece flipping and a Randomize button
- Piece/token preview picker is now an in-window modal overlay 
- Color Pickers now show other colors in use to help with reducing color count.
- Right side is now the GBA portrait workspace: Render to Portrait, auto/manual mouth+eye crops, optional mouth/blink frame generation, 32x32 chibi draft, transparent sentinel color, and palette report
- GBA Portrait Workspace: There is now an area to render your headshot into a GBA portrait, with selectable cropping and some automatic rough frames you can guide with the Picker tools.

v3.1.0 Changelog: 
- Critical Bug Fixed: Closing the window doesn't kill java instance (causes many instances of java to lurk each time you close - please check your task manager to kill lingering instances)
- Bug Fixed: Save/Load not working on old java versions (commonly found installed on Windows)

v3 Bugs Found / Features desired:
- [FTR] Sliders don't have fine-tuned control (you can click on the number labels for increments but it's still helpful if we had a number field. Perhaps also add arrows to the labels around the 0 to coax people into clicking on them naturally. )
- [FTR] Lack of control over AA's two colors used
- [FTR] Randomization buttons like ivycase's fork (https://github.com/ivycase/CharacterCreatorRelease)
- [BUG] Anti-Alias looks upward and sideward for shading which is not how shading actually works. (Need to make it look only downwards in every dir)
- [FTR] Ability to flip pieces horizontally

v3.0.x Changelog:
- Bug Fixed: "Anti-Alias" doesn't account for scaling & rotation
- Bug Fixed: "Anti-Alias" overwrites pixels it shouldn't (eyebrows and other parts of the face - AA should only be touching skin, and light skin at that!)
- Bug Fixed: Portrait border cuts off pixels
- Bug Fixed: Large token images (e.g. FalcoKnight) throw an out of bounds error.
- Bug Fixed: Offset hair & face combos not working correctly with Anti-Alias.
- Feature Added: Save/Load a character edit for further working/tweaking.
- Bug Fixed: Out of bounds on anti-aliasing (rare cases)
- Feature Added: 382040 as the default outline (fe8)
- Feature Added: F8F8C0 F8D070 E89850 987048 604848 (ephraim skin) as a new palette for skin & as the default skin
- Note, the colors are thanks to Rawr776.

## Building / running

Requires a current JDK and sbt. The art resources are copyright protected and intentionally not checked into git.
Download the latest release zip, extract its `resources/` folder next to the project (or set `-Dfecc.resources=/path/to/resources`), then run:

```
sbt run
sbt test
sbt assembly
```

The assembled jar is `target/scala-3.3.6/fecc-assembly-3.2.0.jar`; run it from the folder containing `resources/`.
Save, load and export still use the filename field directly (no file explorer needed); typed relative paths work too.
