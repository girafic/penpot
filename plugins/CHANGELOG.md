## 1.8.0 (Unreleased)

### 🚀 Features

### 🩹 Fixes

- **plugins-runtime:** `Shape.remove()` and `penpot.ungroup()` on the root shape of a page (`page.root`, also returned by `page.findShapes()`) now raise a validation error. It used to delete the root and every shape in the page; the next save then failed, or the page was saved without a root and could no longer be edited. To clear a page, remove the children of its root (`page.root.children.forEach((shape) => shape.remove())`); a loop over `findShapes()` now stops at the root when `throwValidationErrors` is on. Closes #13416.

## 1.7.0 (2026-12-03)

### 🚀 Features

- **plugin-types, plugins-runtime:** Added `penpot.waitForSave(timeout?)` to wait until pending file changes are saved (or there is nothing to save). Rejects on save failure, rollback during the wait, timeout (default 60000 ms), or an invalid timeout. The Error `code` property is `save-timeout`, `rolled-back`, `save-retrying` (an earlier failed save Penpot keeps retrying) or the save failure code.
- **plugin-types, plugins-runtime:** `penpotMgmt` returns `Team`, `Project` and `ProjectFile` objects. Assigning `name` renames teams, projects and files, `project.pinned` pins a project and `file.shared` shares a file as a team library; `createProject`, `createFile`, `moveTo`, `duplicate`, `remove` and `restore` live on the objects. Added `penpotMgmt.listTeams`, `penpotMgmt.createTeam`, `penpotMgmt.getFile`, `listDeletedProjects` and `listDeletedFiles`, and the `manage:projects`, `manage:teams` and `manage:delete` permissions. Restoration uses the dashboard's Trash operation; projects need recoverable files and empty projects cannot be restored; the API exposes no permanent deletion method. Team deletion is not exposed.
- **plugins-runtime, plugin-types**: Added global plugins (`scope: "global"`) that remain active across dashboard and workspace navigation until closed or logged out, with `penpotMgmt` for project and file discovery, file navigation and workspace events. Global scope adds the `allow:global` permission, which users must accept when installing the plugin.
- **plugin-types, plugins-runtime:** Added `penpot.location` with the instance base URL (`baseUrl`), the URL of the current screen (`href`) and its query params (`params`), in the dashboard and the workspace. Params that carry secrets are left out. Requires `content:read`. Closes #13013.
- **plugin-types:** Added `file.features`, the sorted features of the open file, including the features active in the session, such as `render-wasm/v1` when the new render engine (WebGL) draws the file. It is `null` for any other file. Closes #13167.
- **plugin-types:** Added the `contentrollback` event and the `ContentRollback` type. The event fires after the backend rejected some changes and the workspace undid them, with the ids of the files, pages and shapes affected. It fires once the undone data is in the workspace, also when the workspace has to reload the file to undo the changes.

### 🩹 Fixes

- **plugins-runtime:** `Shape.remove()` and `penpot.ungroup()` on the root shape of a page (`page.root`, also returned by `page.findShapes()`) now raise a validation error. It used to delete the root and every shape in the page; the next save then failed, or the page was saved without a root and could no longer be edited. To clear a page, remove the children of its root (`page.root.children.forEach((shape) => shape.remove())`); a loop over `findShapes()` now stops at the root when `throwValidationErrors` is on. Closes #13416.
- **plugin-types:** Clarified that `waitForSave` rejects while a terminal save error remains and recovery may discard unsaved changes.
- **plugins-runtime:** Manifest URLs must use HTTP or HTTPS; malformed URLs and other schemes are rejected before fetching.
- **plugins-runtime:** Manifest requests and new plugin UI navigations add a query parameter using the Penpot frontend build tag, or a fresh random value when the runtime is initialized without a tag. Plugin servers must accept extra query parameters; UI scripts and styles still need their own cache policy.
- **plugins-runtime:** Methods that rejected an invalid value with a plain string (`connectLibrary`, file `restore`, `remove`, `pin`, `export`, `findVersions`, `saveVersion`) now reject with an `Error` carrying the same message.
- **plugin-runtime:** `LibraryComponent.instance()`, `createShapeFromSvg()` and `createShapeFromSvgWithImages()` now create shapes at the page root instead of inside a board at the page origin. Closes #12086.
- **plugin-types, plugin-runtime:** Dashboard property setters now update values after backend success and log failures without interrupting the workspace. File moves reject projects in other teams, backend rejections include their type and code, and `project.fileCount` stays at its listing snapshot. Duplicated projects include their file count and pinned state.
- **plugin-runtime:** Cancel plugin loads before they execute after unloading or logout, and allow reopening plugins that close during startup.
- **plugins-runtime**: `library.connectLibrary()` now resolves once the library's assets are loaded; it used to resolve with an empty library the first time. `library.connected` and `library.availableLibraries()` ignore files opened earlier in the same tab, which used to show up as connected and be left out of the available libraries.
- **plugins-runtime:** Writes now fail with an error while the workspace cannot take them (saves failing, a user who cannot edit, a version preview, a canvas that stopped rendering), whatever the `throwValidationErrors` flag. They used to change the workspace with edits that would never be saved. The error says why. The Inspect tab does not block writes, and undo blocks still open and close.
- **plugins-runtime:** Writes that wait for the server (`createShapeFromSvgWithImages`, `uploadMediaData`, `uploadMediaUrl`, `connectLibrary`) check again when the server answers. If the workspace turned read-only meanwhile (a save failed), the promise rejects with the read-only error: no shape is added and no library is linked. An image the server already stored stays in the file's media, unused.
- **plugins-runtime:** `Shape.component()` returns `null` for a copy whose library is not available, instead of throwing `Assert failed: (uuid? id)`.
- **plugins-runtime:** `Shape.componentRoot()` returns the root of the shape's own component tree. It used to return a shape that pointed at nothing when the copy was on another page or file than its main, and threw when the copy's library was not available.
- **plugins-runtime:** `LibraryComponent.mainInstance()` returns `null` for a deleted component, instead of a shape with an empty `id` whose `parent` throws.
- **plugins-runtime**: `TokenFontFamilies.resolvedValue` and the `fontFamilies` member of `TokenTypographyValue` now keep a family whose name has several words (`Hanken Grotesk`) as one entry, instead of splitting it into an array of its words, and keep names with words the resolver would otherwise read as colors or numbers (`Red Hat Display`, `Press Start 2P`) unchanged.
- **plugins-runtime:** A SES `repairIntrinsics` failure at startup (for example, when a browser extension wraps the native `Temporal` global) no longer leaves the whole app blank. Plugins are skipped for that session, the error is logged, and a telemetry event reports the unavailable runtime; the editor, login and sign-up pages load as usual. Plugins work as before in every other environment. When startup fails, SES has already replaced `Function.prototype.toString` in the host realm before throwing, but no intrinsics are hardened and no sandbox is created. Closes #12924.
- **plugins-runtime:** `Variants.removeProperty()` no longer leaves two variants with the same values. When several variants clash, the top one in the layers panel keeps its values and each lower one gets a numbered value (`Big (1)`, or `(1)` when all its remaining values are empty). Closes #12959.
- **plugins-runtime:** `Variants.properties` and `Variants.currentValues()` keep the order of the variant properties and values when there are more than eight. They used to come back shuffled, so `removeProperty()` and `renameProperty()` could hit the wrong property when called with an index read from `properties`. Closes #13247.

## 1.6.0 (2026-11-10)

### 🚀 Features

- **plugin-types:** Added `LibraryComponent.restore()` to restore a deleted component and its main instance without changing the current page, selection, zoom, or viewport. Requires `library:write` permission and only applies to the current file's library.
- **plugin-types:** Added `Shape.updateMain()`, `LibraryComponent.duplicate()`, writable component `annotation`, and `Library.deletedComponents`. Declared the existing `LibraryComponent.remove()` method.
- **plugin-types:** Added `LibraryContext.tokensSource` to read or set the current file's token source to a connected library, or restore local tokens.
- **plugin-types:** Added `paddingType` (`'simple' | 'multiple'`) to flex and grid layouts and `marginType` (`'simple' | 'multiple'`) to layout children, exposing whether the four padding/margin sides are mirrored or honoured independently.
- **plugin-types**: Added `waitForLayoutUpdate` to wait until pending layout updates have finished. It rejects when the optional timeout elapses, defaulting to 30 seconds so a wait never hangs.
- **plugin-types**: Added `waitForLayoutUpdate` to the `Shape` interface to wait until the pending layout updates of a shape and its children have finished
- **plugin-types**: Added the **motion API** for the keyframe animation of boards (Penpot Motion, behind the `animation/v1` feature): `Board.timeline`, `Board.addTimeline()` and `Page.timelines`; the `Timeline` interface with its settings (`name`, `duration`, `playback`), `keyframes`, `animations` and `markers`, `addKeyframe()`, `addAnimation()`, `addAnimationStyle()`, `addMarker()`, `record()` (auto-keyframe: records the changes a callback makes as keyframes), `valueAt()`, `clear()`, `toCSS()` and `remove()`; and the `Keyframe`, `KeyframeProps`, `PresetAnimation`, `PresetAnimationProps`, `Marker`, `MarkerProps`, `TimelineOptions`, `AnimatableProperty`, `MotionEasing`, `TimelinePlayback`, `PresetAnimationType` and `AnimationStyle` types.
- **plugin-types**: Added `Timeline.exportSettings` (the format, quality, frame rate, size and loop an animation is exported with, as the export panel keeps them; setting it changes the ones given) with the `TimelineExportSettings`, `TimelineExportFormat` and `TimelineExportSize` types, and `Board.animatedCopies` (the component copies in a board that play the animation of their mains) with the `AnimatedCopy` type. `Timeline.toCSS()` now includes the animated component copies of the board.
- **plugin-types**: Added `Timeline.copyAnimation()` to copy the animation of a layer onto other layers of the page, in any board, as pasting a copied animation on the canvas does: each target moves, turns and resizes from where it rests, optionally only some properties, with exact values, at another start or staggered. Its wiggles go along in place of those of the targets that shake the same rows; a wiggle that shakes a span moves with the start (never before 0), and a timeline grows to fit what it gets (a wiggle without an end shakes to the end of the timeline, which does not grow for it). Added the `CopyAnimationOptions` and `CopyAnimationResult` types.
- **plugin-types**: `TimelineExportSettings.format` takes `dotlottie`: a dotLottie archive (`.lottie`) holding the Lottie animation and its images as files.
- **plugin-types**: Added split animations of text layers: `PresetAnimationProps.split` (`'char' | 'word' | 'line'`) plays a preset animation on each character, word or line of a text in turn, with `spread`, `order` and `seed`, readable and settable on `PresetAnimation`; added the `TextSplit` and `TextSplitOrder` types. Only text layers split, and a text plays one kind of units. `AnimationStyle` adds the text styles `typewriter`, `rise-words`, `cascade-lines` and `pop-letters`, for text layers only. `Timeline.toCSS()` plays split animations on the whole text, as the SVG and Lottie exports do.
- **plugin-types**: `PresetAnimationType` takes `blur`: a layer blur from a radius of `amount` pixels (8 by default) to the layer's own, on any layer (one without a blur gets one while it plays) and on each unit of a split text.
- **plugin-types**: Added animation styles of libraries: `Library.animationStyles` and `Library.createAnimationStyle(entries)` (in the library of the file itself) with the `LibraryAnimationStyle` type (`description`, `entries`, `duration`, `remove()`, `clone()`), whose edits every use follows, and the `AnimationStyleEntry` type. `Timeline.applyAnimationStyle(shape, style, start?)` adds a use of a style of the file or of a connected library, and `Timeline.appliedStyles` lists the uses (`AppliedAnimationStyle`: `style`, `name`, `start`, `duration`, `detach()`, `remove()`). `Timeline.animations` no longer lists uses of styles. A style of a library of another file can only be read.
- **plugin-types**: Added audio clips of timelines: `Timeline.audioClips` and `Timeline.addAudioClip(name, data, mimeType, props?)`, which decodes the bytes of an audio file in the browser (MP3, WAV, Ogg, M4A, WebM or FLAC, at most 5 minutes), uploads it and resolves to the new clip, with the `AudioClip` type (`start`, `offset`, `duration`, `speed`, `lane`, `volume`, `muted`, `fadeIn`, `fadeOut`, `locked`, `split()`, `remove()`) and the `AudioClipProps` type. `TimelineExportSettings.audio` says whether an MP4 or WebM export has their sound (`true` by default).
- **plugin-types**: Added the motion token types `duration` (a number of ms or s, resolved to ms) and `cubicBezier` (four numbers `[x1, y1, x2, y2]`) to `TokenType`, with the `TokenDuration` and `TokenCubicBezier` types; no shape takes them, so `applyToken`, `applyToShapes` and `applyToSelected` refuse them. `AnimationStyleEntry.appliedTokens` (`AnimationStyleEntryTokens`) names the tokens that set the start, duration, easing, amount or offsets of an entry; the file of the style resolves them, and setting `LibraryAnimationStyle.entries` with them binds them.
- **plugin-types**: Added `Timeline.toJSON()` (the animation of a board as data, version 1: the board, its duration, playback and markers, the animated layers with their rest pose, pivot, keyframes by property with the easing of each segment and preset animations, the layers of animated component copies with the clock of their main, and the audio clips; `JSON.stringify(timeline)` gives it as text) with the `TimelineJson`, `TimelineJsonLayer`, `TimelineJsonProperty`, `TimelineJsonKeyframe`, `TimelineJsonEasing`, `TimelineJsonPreset`, `TimelineJsonComponent`, `TimelineJsonMarker` and `TimelineJsonAudioClip` types, and `Timeline.toReact()` (React code for motion.dev). They give what the new Motion tab of Inspect gives with the board selected. `Timeline.toCSS()` now gives the CSS of that tab: the classes of the code of Inspect instead of `.penpot-shape-<id>`, keeping the transforms the shapes have at rest.
- **plugin-types**: Added `Timeline.autoplay` and `TimelineOptions.autoplay`: whether the prototype (view mode) plays the animation of a board from its start when it shows the board (`true` by default; `false` keeps the board at rest until it is played). In view mode the animated component copies in a board go on looping on their own clock once its animation has ended.
- **plugin-types**: Added the motion token type `spring` (`{ stiffness, damping, mass }`, DTCG `$type` `spring`) to `TokenType`, with the `TokenSpring` and `TokenSpringValue` types; like the other motion tokens it applies to no shape. Design tokens now bind the settings of preset animations and keyframes too: `PresetAnimation.appliedTokens` and `PresetAnimationProps.appliedTokens` (`AnimationStyleEntryTokens`) name the tokens that set the start, duration, easing, amount or offsets of an animation, and `Keyframe.appliedTokens` and `KeyframeProps.appliedTokens` (`KeyframeTokens`) the token that sets the easing of a keyframe. The file resolves them in its active sets on every page, and setting a bound setting by hand unbinds its token. An easing takes a `cubicBezier` or a `spring` token. `TimelineJsonKeyframe.tokens` names the token of a keyframe in `Timeline.toJSON()`.
- **plugin-types**: Added keyframe entries to animation styles: `AnimationStyleEntry` is now `PresetStyleEntry | KeyframesStyleEntry`. A `KeyframesStyleEntry` (`type: 'keyframes'`, with `property`, `index`, `start`, `duration` and `keyframes`, each a `KeyframesStyleEntryKeyframe`) holds the keyframes of one property, their values relative to the layer that plays them (offsets for the position and rotation, factors for the size), and plays in that span of the row of the property on every layer that uses the style, but where the layer has keyframes of its own in that row (from the first to the last of them), which play instead; `createAnimationStyle` and `LibraryAnimationStyle.entries` take them, a style holding at most 256 keyframes. Added `LibraryAnimationStyle.updateFromShape(shape)`, which saves what a layer that uses the style plays now, its rows of keyframes too, into the style, and every use follows. Detaching a use, or removing its style, gives its layer the keyframes of its keyframe entries. In `Timeline.toJSON()` the keyframe entries of a use are not listed as presets: their keyframes are in the properties.
- **plugin-types**: Split text plays by its units in the code and the markup exports: `Timeline.toCSS()` gives a rule for each character or word (the class `penpot-unit-<n>`, which `generateMarkup` puts on a span around it), `toReact()` a `motion.span` for each, and `toJSON()` their keyframes in the new `TimelineJsonLayer.units` (`TimelineJsonUnits`); a split by lines plays on the whole text there. The SVG, Lottie and dotLottie exports play every kind of units, each as its own picture (an underlined or struck text plays whole). Turned layers, and layers with shadows or blur, sit where they are in these exports.
- **plugin-types**: Added the effects of audio clips, as the Effects section of the design tab sets them: `AudioClip.pan` (a balance from -1, only the left speaker, to 1, only the right one; 0 by default, both at full level), `lowCut` and `highCut` (in Hz), `compressor` (how much it evens the loudness out, 0 to 1), each `null` for none, `echo` (`AudioEcho`: `time`, `feedback`, `mix`) and `reverb` (`AudioReverb`: `decay`, `mix`), objects or `null`, and `normalize()`. Setting an echo or a reverb takes a part of one too (`Partial<AudioEcho>`, `Partial<AudioReverb>`): the values not given start where turning the effect on in the design tab does. `normalize()` sets the volume so the loudest sample of the part the clip plays sounds at -1 dB and resolves to that volume; it rejects when the clip is gone or locked or the plugin may not change the page, before the file is loaded and after, and when the file does not load.
- **plugin-types**: The animated component copies in a board play the audio clips of the board of their main, on their own clock, once for all the copies of one main (see `Board.animatedCopies`), in the workspace, in view mode and in MP4 and WebM exports; `Timeline.audioClips` still lists only the board's own clips.
- **plugin-types**: Added `Group.maskMode` with the `MaskMode` type (`'alpha' | 'alpha-inverted' | 'luma' | 'luma-inverted'`): how the mask of a masked group keeps its other layers, by its opacity or by its luminance, inverted or not, as the track mattes of motion tools do; `null` for a group that is not a mask. An inverted mask keeps what is outside it, so its group spans all its layers. The SVG export writes it as the type of the SVG mask, the Lottie export as the track matte `tt` (lottie-web does not play `luma-inverted`).
- **plugin-types**: The Lottie export makes a layer that follows another a child (`parent`) of its leader's layer where Lottie plays the follow as the canvas does (no delay, position, rotation and scale taken, no opacity, an evenly scaling leader that never flips); the others still play by keyframes.
- **plugin-types**: Added `Timeline.ikOf(shape)` and `Timeline.setIk(shape, ik)` with the `Ik`, `IkProps`, `IkBend` and `IkEnd` types: the end of a chain of two follows reaches a goal layer, its two links turning every frame so its pivot lands on the goal's, the elbow bending clockwise or not, the end turning along, keeping its angle or taking the goal's turn.
- **plugin-types**: `AnimatableProperty` takes `path`: the outline of a path layer as keyframes, an SVG path like its `d` in page coordinates where the path rests, which morphs from one keyframe to the next (points added where two outlines have not as many). `Keyframe.value`, `KeyframeProps.value` and `Timeline.valueAt()` give and take it as a string. Only path layers take it, with no motion path, and no animation style holds it. The SVG export plays it by SMIL, the Lottie export as animated paths, the video exports as the canvas; `Timeline.toCSS()` and `toReact()` leave it out, and `Timeline.toJSON()` gives it as the SVG path of the outline in the own frame of the path.
- **plugin-types**: Added `Keyframe.fixedStart` for `path` keyframes: `true` keeps the first point and the way round of its outline as given (start the `value` at the point wanted), so it pairs first point to first point with the keyframe before instead of being turned to the shortest way; `false` matches it on its own again. Other keyframes have none.
- **plugin-types**: Added `Timeline.followOf(shape)` and `Timeline.setFollow(shape, follow)` with the `Follow`, `FollowProps` and `FollowFrom` types: a layer follows another layer of its board, taking what the leader does from its first frame on (`from: 'start'`) or all that moves it from where it rests, as a layer of a group does (`from: 'rest'`), after a `delay`; it moves with the leader's pivot, turns and scales around it and, with `opacity`, fades with the leader. A leader the layer is in, holds or is followed by is refused. The SVG, CSS, Lottie and code exports play a follow by keyframes made from it.
- **plugin-types**: Added `Timeline.trimModeOf(group)` and `Timeline.setTrimMode(group, mode)` with the `TrimMode` type (`'together' | 'in-turn'`): a group's `trimStart`, `trimEnd` and `trimOffset` keyframes draw the layers in it, each as far along its own outline or one after another as if their outlines made one, the topmost first. The group draws nothing itself; in a trimmed group in a trimmed group the nearest one draws them, and `valueAt` gives the group's own trim.
- **plugin-types**: Added offset lines: `Path.makeOffsetLines(settings?)` makes a group holding the path hidden and `count` paths parallel to it, `spacing` px apart, their colour and opacity going from the inner side to the outer one, and `Group.offsetLines` reads and sets how they are made (`OffsetLines`: the `OffsetLinesSettings` `count`, `spacing`, `width`, `innerColor`, `innerOpacity`, `outerColor`, `outerOpacity`, `stripeEvery`, `stripeDim` and `accents`, each an `OffsetLineAccent` of its own `line`, `color`, `opacity` and `width`, and the `source` path), making them again from the source. A line leaves out what would come nearer the path than it goes, but at the ends of an open path; lines outside a sharp corner go round it, those inside it meet in its point. A copy of a component takes them from its main. The SVG and Lottie exports trim a line of several pieces along them all, as the canvas does.
- **plugin-types**: `Stroke` has `strokeDash`, `strokeGap` and `strokeDashOffset`, the dash pattern of a `dashed` stroke (the offset is new: where the pattern starts along the stroke), and `AnimatableProperty` has `strokeDash`, `strokeGap` and `strokeDashOffset`: keyframes on a dashed stroke grow, shrink and march its dashes. The SVG and Lottie exports play them; in an SVG a stroke that trims too plays its trim only.
- **plugin-types**: `AnimatableProperty` has `fillGradient`: keyframes of the whole gradient of a gradient fill, a `Gradient` each (`Keyframe.value`, `KeyframeProps.value`, `Timeline.valueAt()` and the keyframes of `KeyframesStyleEntry` take and give it). Its points, width and stops (color, opacity and offset) blend from one keyframe to the next; a gradient of fewer stops gets stops that draw as it does, so each of its stops goes to the nearest of the next; a change from linear to radial holds. The SVG export plays it by SMIL (a radial one of a path keeps its points), the Lottie export as an animated gradient, `Timeline.toCSS()` with registered custom properties (`@property`), `toReact()` as `backgroundImage`, and `Timeline.toJSON()` gives it with the fields of `Gradient`.
- **plugin-types**: `AnimatableProperty` has `fontSize`, `letterSpacing`, `lineHeight` and `fontWeight`: keyframes of the type style of a text layer. `fontSize` is the size of its first span, the other spans keeping their share of it; `letterSpacing` and `lineHeight` set all its spans and paragraphs; `fontWeight` sets its spans in the face of their font nearest it, in steps from one weight the font has to the next. The text is laid out again as they play, in the workspace, in view mode and in video and GIF exports; `Timeline.toCSS()` and `toReact()` play them on the element of the text, and the SVG, Lottie and dotLottie exports keep the text as it rests.
- **plugin-types**: `AnimatableProperty` has `strokeWidthTop`, `strokeWidthRight`, `strokeWidthBottom` and `strokeWidthLeft`: keyframes of the width of each side of a stroke of a rectangle or a board, one by one, which the workspace, view mode and the video and GIF exports play. A `strokeWidth` keyframe on a stroke with widths per side now sets every side without keyframes of its own (before, it showed no change). `Timeline.toCSS()` and `toReact()` give them as `border-width` with four values; the SVG, Lottie and dotLottie exports draw the stroke as wide all round.
- **plugin-types**: `AnimatableProperty` has the spacing of auto layouts: `rowGap`, `columnGap`, `topPadding`, `rightPadding`, `bottomPadding` and `leftPadding` of a board with a flex or grid layout, and `topMargin`, `rightMargin`, `bottomMargin`, `leftMargin`, `minWidth`, `maxWidth`, `minHeight` and `maxHeight` of a layer in one (named as in `FlexLayout` and `LayoutChildProperties`). The layers are laid out again as they play, in the workspace, in view mode and in video and GIF exports; `Timeline.toCSS()` and `toReact()` give them as `gap`, `padding`, `margin` and the least and most sizes, and the SVG, Lottie and dotLottie exports keep the layers where they rest.
- **plugin-types**: `AnimatableProperty` has `strokeGradient`: keyframes of the whole gradient of a gradient stroke, a `Gradient` each, which blend as those of `fillGradient` do. They play in the workspace, in view mode and in video and GIF exports; the SVG export plays them by SMIL and Lottie as an animated gradient stroke (gradient strokes now draw as Lottie vectors, not as images).
- **plugin-types**: `AnimatableProperty` has `depthFocus`, `depthFade` and `depthBlur`: keyframes of the depth cues of a board that has them (see `Board.depthFocus`), which play in the workspace, in view mode and in video and GIF exports, and on the layers they cue in the SVG and CSS exports.
- **plugin-types**: `fillOpacity` and `strokeOpacity` keyframes play on gradient and image fills and strokes too, not only on flat ones: the opacity of the whole paint, in the workspace, in view mode and in video and GIF exports, by `fill-opacity` and `stroke-opacity` in the SVG export, as the opacity of the Lottie gradient fill or stroke, and in CSS and React as the opacity of the stops of a gradient background.
- **plugin-types**: `Group.offsetLines = null` removes the offset lines of a group: the lines go and their source shows again, in place of the group unless it holds other layers or plays an animation of its own.
- **plugin-types**: `LinkEasing`, the curve of a link with a range, takes what a keyframe's easing takes but `hold`: a preset name, a bezier (`{ type: 'bezier', curve }`) or a spring (`{ type: 'spring', stiffness, damping, mass }`), which may swing past the end of the output. `Link.easing` gives a bezier or a spring as such an object.
- **plugin-types**: `OffsetLinesSettings.stripeDim` dims the striped lines: it takes that share of their opacity away, whatever the colours, in place of moving their colour back towards the inner one, which made them brighter when the inner side is the brighter. A line with an accent is never dimmed.
- **plugin-types**: Added wiggles: `Timeline.wiggle(shape, wiggle)`, `Timeline.wigglesOf(shape)` and `Timeline.unwiggle(shape, property)` with the `Wiggle`, `WiggleProps` and `WiggleProperty` types. A property of a layer or of the board shakes at random but the same each time, on top of what it plays, as the wiggle expression of After Effects: about `frequency` times a second to a new value within `amplitude` of it, with `octaves` of finer shakes, from `start` to `end` growing and fading over `fade` ms; `position` shakes x and y each their own way, `scale` both scales together, and a `seed` keeps the shakes they are; a copy beside the layer gets a new one, a layer pasted after a cut keeps it. A wiggle takes the place of those that shake one of its rows, so no row shakes twice. Over the whole of a looping timeline without a fade it ends as it starts. Every export plays it as keyframes.
- **plugin-types**: Added riding a path: `Timeline.pathFollowOf(shape)` and `Timeline.setPathFollow(shape, pathFollow)` with the `PathFollow` and `PathFollowProps` types, and the `pathProgress` animatable property. A layer rides the outline of another shape of its board (a path, a boolean, a rectangle with its rounded corners, an ellipse, a board): its pivot sits as far along it as its `pathProgress` says, past 1 round a closed outline again, turned along it with `orient` and by `turn` degrees more. Its own `x` and `y` keyframes and links do not play while it rides, a wiggle of its position shakes it around the path; the path may move, morph or follow, and a layer rides a path or follows a leader, not both. Every export plays it by keyframes.
- **plugin-types:** `Stroke` exposes per-side widths for boards and rectangles, also supported by `borderWidth` and `dimension` tokens. Read-only `strokeWidthType` reports `simple` when all four effective widths match, otherwise `multiple`.
- **plugin-types**: `Timeline.toReact()` gives the whole board as JSX now, the elements and classes of the HTML of Inspect (`generateMarkup`) with the animated layers as `motion` elements, so the CSS of Inspect (`generateStyle`) lays it out; a layer keeps the transform its CSS gives it at rest while it moves, a split text its spaces, and a hold needs no import of `steps`. `Timeline.toCSS()` and `toReact()` play the trim of strokes: `generateMarkup()` writes the SVG of a trimmed layer with its outline of length 1 (`pathLength`), a piece per subpath and the elements that paint its strokes marked `data-penpot-trim` with where their piece starts, which the CSS selects and the JSX makes `motion` elements. Ellipses are round in the CSS of `generateStyle()`.

### 🩹 Fixes

- **plugins-runtime:** `LibraryComponent.remove()` now rejects linked-library and missing component handles, and does nothing for an already deleted component.
- **plugins-runtime**: An interaction obtained from `Shape.interactions` now keeps addressing that interaction instead of the position it held when the array was read. Removing every interaction of a shape from a single read removes all of them rather than leaving some behind, and writing through a held interaction after an earlier one is removed no longer lands on a different interaction.
- **plugins-runtime**: `Shape.removeInteraction()` now rejects an interaction belonging to a different shape with a validation error, instead of removing whichever interaction sat at the same position on the target shape.
- **plugins-runtime**: Writing `trigger`, `delay` or `action` on an interaction the shape no longer has now raises a validation error. The write used to be sent to the workspace with no position to apply it at, where it failed out of the plugin's reach: nothing was written and nothing was reported.
- **plugins-runtime**: `Library.createComponent()` now rejects invalid input (an empty shape list, or a shape inside a component copy) with a validation error instead of returning a component proxy pointing at nothing.
- **plugins-runtime**: Setting an individual padding/margin side (`leftPadding`, `topMargin`, …) now re-derives the padding/margin type, switching to `multiple` when the four sides stop being symmetric (so the value is actually painted) and back to `simple` once top/bottom and left/right are mirrored again.
- **plugins-runtime**: Removed the premature deep-hardening of the host plugin context, which froze shared host functions (including `Function.prototype`) before SES override taming, causing `TypeError: Cannot assign to read only property 'toString'` on later host-side function extension. Related to #11001.
- **plugins-runtime**: The plugin modal no longer shows two resize grips in Firefox. Firefox now shows only its native grip. Closes #11795.
- **plugins-runtime**: Fixed the `fontFamilies` token property mapping so `Shape.applyToken(token, ["fontFamilies"])` resolves to the canonical `:font-family` attribute and applied-token readback exposes the documented `fontFamilies` key instead of the undocumented singular `fontFamily`. Closes #11405.
- **plugins-runtime**: Opening a plugin no longer drops running background plugins (`allowBackground`, such as the MCP plugin) from the runtime registry. They kept running, but their UI messages were no longer delivered to the plugin and they could no longer be unloaded, so MCP tasks timed out after another plugin was opened.
- **plugins-runtime**: `Shape.applyToken()`, `Token.applyToShapes()` and `Token.applyToSelected()` now reject an explicit per-side stroke width property (`strokeWidthTop`, `strokeWidthRight`, `strokeWidthBottom`, `strokeWidthLeft`) on shapes other than boards and rectangles, matching the `strokes` setter. The uniform `strokeWidth` property keeps working on every shape. Closes #12319.

## 1.5.0 (2026-07-08)

### 💣 Breaking changes & Deprecations

- **plugins-runtime**: changes outside the current page now raise a validation error when the target belongs to a page that is not currently active, instead of silently operating on the active page.
- **plugin-types**: Change return type of `combineAsVariants`
- **plugin-types**: Removed the `type` (`'layer-blur'`) property from the `Blur` interface; a blur is now described only by `id`, `value` and `hidden`.
- **plugin-types:** Deprecate the legacy `Image` shape interface — image shapes exist only for backward compatibility with old files; new images are embedded in a `Fill` via its `fillImage` (an `ImageData`).
- We've solved several inconsistencies accross the API, if you relied on an undocumented property or method be aware that might have changed.

### 🚀 Features

- **plugin-types**: Added the design **tokens API**: `Library.tokens` (a `TokenCatalog` exposing `themes`/`sets`, `addTheme`, `addSet`, `getThemeById`, `getSetById`), the `TokenSet` and `TokenTheme` interfaces, the full `Token` union (`TokenColor`, `TokenDimension`, `TokenBorderRadius`, `TokenShadow`, `TokenTypography`, `TokenFontFamilies`, etc.) with `value`/`resolvedValue`/`resolvedValueString`, `Shape.tokens` and `Shape.applyToken()`, per-token `applyToShapes()`/`applyToSelected()`, and the `TokenType` and `TokenProperty` types. Notable behaviors:
  - `TokenCatalog.addSet` accepts an optional `active` flag to create an already-active set (sets are inactive by default).
  - `TokenTheme.addSet` and `TokenTheme.removeSet` accept a token set id (`string`) in addition to a `TokenSet`.
  - `TokenSet.addToken` resolves references against all token sets, allowing references to tokens in inactive sets.
  - A `fontFamilies` token's `resolvedValue` returns the resolved family list as `string[]`.
- **plugin-types**: Added `backgroundBlur` property for shapes (a `Blur` applied to the content behind the shape)
- **plugin-types**: Added a `hidden` flag to `penpot.ui.open()` options to open the plugin without showing the modal
- **plugins-runtime**: Added `version` field that returns the current version
- **plugins-runtime**: Added optional parameter `throwOnError` to `penpot.ui.sendMessage` (default false, backwards-compatible)
- **plugin-types**: Added a `penpot.flags` subcontext with the flag `naturalChildOrdering`
- **plugin-types**: Added flag `throwValidationErrors` to enable exceptions on validation
- **plugin-types**: `penpot.openPage()` now returns `Promise<void>` and should be awaited before performing operations on the new page
- **plugin-types:** Change `LibraryComponent.isVariant()` return type to type guard `this is LibraryVariantComponent`
- **plugin-types**: Added `createVariantFromComponents`
- **plugin-types**: Added `textBounds` property for text shapes
- **plugin-types**: Fix missing `webp` export format in `Export.type`
- **plugin-types**: Added `fixedWhenScrolling` property for shapes
- **plugin-types**: Added `Page.remove()` to remove a page from the file (the last remaining page cannot be removed; removing the active page activates another one)
- **plugin-types**: Added `RulerGuide.remove()` to remove a ruler guide
- **plugin-types**: Added `File.validate()` to run the file's referential-integrity validation and return the list of errors found (empty when the file is valid) — the same errors the backend rejects on save
- **plugin-types**: Added `Shape.resetOverrides()` to restore a component copy's attributes (and its children's) to the linked main component, like the "reset overrides" action on the Penpot interface

### 🩹 Fixes

- **plugins-runtime**: The validation error raised when setting a `fontWeight` the current font has no variant for now lists the weights the font supports.
- **plugins-runtime**: Fix inverted validation that rejected valid values (and accepted invalid ones) on text range `align`, `direction`, `textDecoration`, `letterSpacing` and on layout child `zIndex`.
- **plugins-runtime**: Array-typed properties (e.g. `page.flows`, `shape.exports`, `shape.shadows`, layout `rows`/`columns`, ruler guides, path `commands`) now always return an array, returning an empty array instead of `null` when there are no items
- **plugin-types**: Fix `CommonLayout.horizontalSizing`/`verticalSizing` values, which were typed as `'fit-content'` but the runtime uses `'fix'` (now `'fix' | 'fill' | 'auto'`)
- **plugin-types**: Fix `Shape.layoutCell` type, which pointed to `LayoutChildProperties` instead of `LayoutCellProperties`
- **plugin-types**: Mark the interaction `animation` as optional (`animation?: Animation`) to match interactions that have no animation
- **plugin-types**: Fix penpot.openPage() to navigate in same tab by default
- **plugin-types**: Rename `LibraryTypography.fontFamilies` to `fontFamily` to match the runtime (it holds a single font family, not an array)
- **plugin-runtime:** Setting a `LibraryColor`'s `gradient` or `image` now clears the other color representations (solid/gradient/image are mutually exclusive), so the result is a valid color instead of being rejected with "expected valid color"
- **plugin-types:** Mark members that have no runtime setter as `readonly`, fixing a mismatch where they were typed as writable: font metadata (`Font.*`, `FontVariant.*`, `FontsContext.all`), the `Ellipse`/`Image`/`SvgRaw` `type` discriminants (now consistent with the other shapes), `File.name`/`pages`/`revn`, `Page.root`, `TokenTheme.activeSets`, `Variants.properties`, `ImageData.*`, the board guide value objects (`GuideColumn`/`GuideRow`/`GuideSquare` and their params — `board.guides` returns a formatted snapshot, so reconfiguring means reassigning the whole array), the `Point` and `Bounds` value objects, the `Penpot.ui`/`Penpot.utils` subcontexts, the derived `Boolean` path data (`d`/`content`/`commands` are computed from the operands; `Boolean` is not editable like a `Path`), and the `EventsMap` event entries (a type-only event→callback map, never assigned). Members that do expose a setter stay writable: `Board.children`, `Path.d`/`content`/`commands` and `FileVersion.label`.
- **plugins-runtime**: `Shape.rotation` (and `Shape.rotate()`) now reject `NaN`/non-finite values instead of letting them reach the geometry layer as an invalid move vector (which surfaced as an error toast).
- **plugins-runtime**: The positional variant-property operations (`Variants.removeProperty`, `Variants.renameProperty`, `LibraryVariantComponent.setVariantProperty`) now reject an out-of-range `pos` instead of letting it reach the data layer as an index-out-of-bounds error (which surfaced as an error toast).
- **plugins-runtime**: `createShapeFromSvg`/`createShapeFromSvgWithImages` now reject malformed SVG markup up front instead of failing asynchronously inside the import pipeline (which surfaced as an "SVG is invalid or malformed" error toast).
- **plugins-runtime**: Setting `FileVersion.label` no longer raises an internal error toast after renaming the version (the internal rename event was built with a misplaced argument).
- **plugins-runtime**: `Text.getRange(start, end)` now clamps an `end` past the text length to the character count instead of throwing an internal `TypeError` when reading the range's `characters`.
- **plugins-runtime**: `penpot.openPage()` (and `Page.openPage()`) now resolves immediately when the target page is already active, instead of waiting forever for a page-initialization event that never fires.
- **plugins-runtime**: `Shape.shadows`, `Shape.exports` and grid `rows`/`columns` now return live proxies, so writing a member on a returned shadow/export/track (e.g. `shape.shadows[0].blur = 7`) persists to the shape instead of mutating a detached snapshot that was silently discarded. The shadow `color` remains a plain snapshot (reconfigure it by assigning `shadow.color`).
- **plugins-runtime**: Setting a variant component's `path` now renames the whole variant (its container and every main instance), like the `name` setter already did, instead of renaming only the component and leaving the file referentially inconsistent (which the backend rejected on save with a `variant-component-bad-name` error).
- **plugins-runtime**: `Page.getSharedPluginDataKeys(namespace)` now works instead of always raising a namespace validation error: the implementation expected a spurious leading argument, so the caller's `namespace` was read as a missing second argument.
- **plugins-runtime**: Storing plugin data on a connected (non-local) shared library is now consistently rejected with a `setPluginData-non-local-library` error on the `Library` object as well as its assets (colors, typographies, components). Previously the `Library` object accepted the write and applied it optimistically, but plugin data is not part of library synchronization and the change only persists when the caller can edit the library file — on a read-only shared library it failed silently and was lost on reload. Plugin data can only be stored on the file currently being edited.

## 1.4.2 (2026-01-21)

- **plugin-runtime:** fix atob/btoa functions

## 1.4.0 (2026-01-21)

### 🚀 Features

- switch component ([7d68450](https://github.com/penpot/penpot-plugins/commit/7d68450))
- Add variants to plugins API ([04f3c26](https://github.com/penpot/penpot-plugins/commit/04f3c26))
- format ci job ([17b5834](https://github.com/penpot/penpot-plugins/commit/17b5834))
- fix problem with ci ([4b3c50f](https://github.com/penpot/penpot-plugins/commit/4b3c50f))
- change in workflow ([3a69f51](https://github.com/penpot/penpot-plugins/commit/3a69f51))
- **plugin-types:** add methods to modify the index for shapes ([4ad50af](https://github.com/penpot/penpot-plugins/commit/4ad50af))
- **plugin-types:** change content type and added new attributes ([dbb68a5](https://github.com/penpot/penpot-plugins/commit/dbb68a5))
- **plugins-runtime:** add data method to image data ([f077481](https://github.com/penpot/penpot-plugins/commit/f077481))
- **plugins-runtime:** fix problem with linter ([30f4984](https://github.com/penpot/penpot-plugins/commit/30f4984))
- **plugins-runtime:** allow openPage() to toggle opening on a new window or not ([da8288b](https://github.com/penpot/penpot-plugins/commit/da8288b))

### 🩹 Fixes

- package-lock.json ([d1d940a](https://github.com/penpot/penpot-plugins/commit/d1d940a))
- fonts gdpr & switch provider ([d63231e](https://github.com/penpot/penpot-plugins/commit/d63231e))
- missing changes ([b8fc936](https://github.com/penpot/penpot-plugins/commit/b8fc936))
- format ci ([e0fab2e](https://github.com/penpot/penpot-plugins/commit/e0fab2e))
- fetch main only in pr ([e48c5d4](https://github.com/penpot/penpot-plugins/commit/e48c5d4))

### ❤️ Thank You

- alonso.torres
- Juanfran @juanfran
- Michał Korczak
- Miguel de Benito Delgado
- Pablo Alba

## 1.3.2 (2025-07-04)

### 🩹 Fixes

- plugins-runtime public package.json ([70fd69f](https://github.com/penpot/penpot-plugins/commit/70fd69f))

### ❤️ Thank You

- Juanfran @juanfran

## 1.3.1 (2025-07-04)

### 🚀 Features

- plugins-runtime as npm library ([41c56b1](https://github.com/penpot/penpot-plugins/commit/41c56b1))

### 🩹 Fixes

- package-lock.json ([16b29f8](https://github.com/penpot/penpot-plugins/commit/16b29f8))

### ❤️ Thank You

- Juanfran @juanfran

## 1.3.0 (2025-06-25)

### 🚀 Features

- **plugin-types:** add skipChildren to exports ([b3373ba](https://github.com/penpot/penpot-plugins/commit/b3373ba))
- **plugins-runtime:** change plugins modal z-index ([c6a4a7d](https://github.com/penpot/penpot-plugins/commit/c6a4a7d))
- **plugins-runtime:** adds max resize to the screen size ([f2fe501](https://github.com/penpot/penpot-plugins/commit/f2fe501))
- **plugins-runtime:** adds localstorage wrapper API for plugins ([0006ca9](https://github.com/penpot/penpot-plugins/commit/0006ca9))
- **plugins-runtime:** add generateFontFaces method ([30e1d02](https://github.com/penpot/penpot-plugins/commit/30e1d02))
- **poc-state-plugins:** add some methods to the example ([b95961a](https://github.com/penpot/penpot-plugins/commit/b95961a))
- **poc-state-plugins:** example using the localstorage api ([b101523](https://github.com/penpot/penpot-plugins/commit/b101523))

### 🩹 Fixes

- **plugin-colors-to-tokens:** adapt to Penpot tokens metadata format ([3a1ff00](https://github.com/penpot/penpot-plugins/commit/3a1ff00))
- **plugin-colors-to-tokens:** avoid unvalid character in names ([dd0fd1a](https://github.com/penpot/penpot-plugins/commit/dd0fd1a))
- **plugin-types:** add missing board properties ([de4a2a0](https://github.com/penpot/penpot-plugins/commit/de4a2a0))
- **plugin-types:** fix problem with type ([9759964](https://github.com/penpot/penpot-plugins/commit/9759964))
- **plugins-runtime:** add allow-same-origin to iframe ([65d5351](https://github.com/penpot/penpot-plugins/commit/65d5351))
- **plugins-runtime:** fixes null checking issue ([6b5b562](https://github.com/penpot/penpot-plugins/commit/6b5b562))
- **plugins-runtime:** fix problem with resize modal position ([45dc41d](https://github.com/penpot/penpot-plugins/commit/45dc41d))
- **plugins-styles:** migrate to fonts css api v2 ([45a9ee9](https://github.com/penpot/penpot-plugins/commit/45a9ee9))

### ❤️ Thank You

- alonso.torres
- Martynas Barzda
- Xavier Julian

## 1.2.0 (2025-02-27)

### 🚀 Features

- upgrade nx & angular & prettier ([32de075](https://github.com/penpot/penpot-plugins/commit/32de075))
- add ui.resize & ui.size api ([815181d](https://github.com/penpot/penpot-plugins/commit/815181d))
- colors to tokens export plugin ([7f8a011](https://github.com/penpot/penpot-plugins/commit/7f8a011))
- transform color & opacity to rgba ([9a3e6e0](https://github.com/penpot/penpot-plugins/commit/9a3e6e0))
- **plugin-colors-to-tokens:** only rgba when the opacity is not 1 ([e922cf9](https://github.com/penpot/penpot-plugins/commit/e922cf9))
- **plugin-types:** deprecated fields in colors ([6adcc4c](https://github.com/penpot/penpot-plugins/commit/6adcc4c))
- **plugins-runtime:** add upload svg with images ([df925b5](https://github.com/penpot/penpot-plugins/commit/df925b5))

### 🩹 Fixes

- duplicated css ([19ca648](https://github.com/penpot/penpot-plugins/commit/19ca648))
- add error styles on invalid input ([1c29c34](https://github.com/penpot/penpot-plugins/commit/1c29c34))
- remove nonexistent api ([3837f1c](https://github.com/penpot/penpot-plugins/commit/3837f1c))

### ❤️ Thank You

- alonso.torres
- Juanfran @juanfran
- Michał Korczak

## 1.1.0 (2024-12-12)

### 🚀 Features

- updated doc links ([cb49dfb](https://github.com/penpot/penpot-plugins/commit/cb49dfb))
- **plugin-types:** add support for file history versions ([eab57d7](https://github.com/penpot/penpot-plugins/commit/eab57d7))

### 🩹 Fixes

- styles rename layers ([40e08f8](https://github.com/penpot/penpot-plugins/commit/40e08f8))
- **rename-layers:** i#8951 disable buttons when empty ([#8951](https://github.com/penpot/penpot-plugins/issues/8951))

### ❤️ Thank You

- alonso.torres
- María Valderrama @mavalroot
- Marina López @cocotime

# 1.0.0 (2024-10-25)

### 🚀 Features

- **plugins-runtime:** add close callback to load api ([aeddab7](https://github.com/penpot/penpot-plugins/commit/aeddab7))
- **runtime:** unload plugin ([b4d0463](https://github.com/penpot/penpot-plugins/commit/b4d0463))

### 🩹 Fixes

- search in icons plugin ([b4664a2](https://github.com/penpot/penpot-plugins/commit/b4664a2))
- **table-plugin:** i#8965 empty cell values when importing csv files ([#8965](https://github.com/penpot/penpot-plugins/issues/8965))

### ❤️ Thank You

- alonso.torres
- Juanfran @juanfran
- María Valderrama @mavalroot
- Marina López @cocotime

## 0.12.0 (2024-10-04)

### 🚀 Features

- e2e tests ([1371af9](https://github.com/penpot/penpot-plugins/commit/1371af9))
- add build to CI ([a434209](https://github.com/penpot/penpot-plugins/commit/a434209))
- **api-doc:** update readme ([99ff81d](https://github.com/penpot/penpot-plugins/commit/99ff81d))
- **docs:** add examples for new permissions ([2f0f7a6](https://github.com/penpot/penpot-plugins/commit/2f0f7a6))
- **e2e:** add screenshots ENV variable ([9292bf2](https://github.com/penpot/penpot-plugins/commit/9292bf2))
- **plugin-types:** add ruler guides and new zoom methods ([c8066be](https://github.com/penpot/penpot-plugins/commit/c8066be))
- **plugin-types:** add apis for comments ([e34e56c](https://github.com/penpot/penpot-plugins/commit/e34e56c))
- **plugin-types:** update comment related methods ([50bc7ba](https://github.com/penpot/penpot-plugins/commit/50bc7ba))
- **plugin-types:** removed old method and replaced with attributes ([1866299](https://github.com/penpot/penpot-plugins/commit/1866299))
- **plugins-runtime:** plugin live reload ([bbc77e4](https://github.com/penpot/penpot-plugins/commit/bbc77e4))
- **plugins-runtime:** adds new permissions `comment:read`, `comment:write` and `allow:downloads` ([5adbee2](https://github.com/penpot/penpot-plugins/commit/5adbee2))
- **plugins-runtime:** expose some public JS APIs to the plugins code ([22dfa92](https://github.com/penpot/penpot-plugins/commit/22dfa92))
- **poc-state-plugin:** add new functions to the plugin to test comments and rulers ([6adee11](https://github.com/penpot/penpot-plugins/commit/6adee11))
- **rename-layers:** final review - undo group ([2909bcc](https://github.com/penpot/penpot-plugins/commit/2909bcc))
- **runtime:** refactor plugin state ([16595c2](https://github.com/penpot/penpot-plugins/commit/16595c2))
- **runtime:** remove deprecated method ([ccc5f78](https://github.com/penpot/penpot-plugins/commit/ccc5f78))
- **table-plugin:** enhancement save config ([07af57d](https://github.com/penpot/penpot-plugins/commit/07af57d))

### 🩹 Fixes

- **e2e:** update dump params to shape model ([ade39ee](https://github.com/penpot/penpot-plugins/commit/ade39ee))
- **plugin-types:** optional path curves ([0ea57f1](https://github.com/penpot/penpot-plugins/commit/0ea57f1))
- **plugins-runtime:** clean pending timeouts ([8870dda](https://github.com/penpot/penpot-plugins/commit/8870dda))
- **plugins-runtime:** prevent plugin execution after close ([b65492a](https://github.com/penpot/penpot-plugins/commit/b65492a))
- **plugins-styles:** import svg inline ([567b0b5](https://github.com/penpot/penpot-plugins/commit/567b0b5))
- **runtime:** ses errorTrapping interferes with penpot error handler ([8c0e36d](https://github.com/penpot/penpot-plugins/commit/8c0e36d))
- **runtime:** prevent override Penpot objects ([120e9e5](https://github.com/penpot/penpot-plugins/commit/120e9e5))

### ❤️ Thank You

- alonso.torres
- Juanfran @juanfran
- María Valderrama @mavalroot

## 0.10.0 (2024-07-31)

### 🚀 Features

- change permissions names ([99126f8](https://github.com/penpot/penpot-plugins/commit/99126f8))
- stop offering icons in the style library ([5a219e9](https://github.com/penpot/penpot-plugins/commit/5a219e9))
- new publish script ([5114e78](https://github.com/penpot/penpot-plugins/commit/5114e78))
- init e2e test ([b0af705](https://github.com/penpot/penpot-plugins/commit/b0af705))
- **docs:** how api docs are generated ([e047977](https://github.com/penpot/penpot-plugins/commit/e047977))
- **docs:** basic css theme for typedoc ([0eac44d](https://github.com/penpot/penpot-plugins/commit/0eac44d))
- **plugin-types:** update API types ([bffa467](https://github.com/penpot/penpot-plugins/commit/bffa467))
- **plugin-types:** add pages info to the file ([b54edb3](https://github.com/penpot/penpot-plugins/commit/b54edb3))
- **plugin-types:** add parent reference to the shape ([2588778](https://github.com/penpot/penpot-plugins/commit/2588778))
- **plugin-types:** add root shape reference to the pages ([c712759](https://github.com/penpot/penpot-plugins/commit/c712759))
- **plugin-types:** add undo block operations to api ([1d3ad89](https://github.com/penpot/penpot-plugins/commit/1d3ad89))
- **plugins-runtime:** update selection ([f36fa23](https://github.com/penpot/penpot-plugins/commit/f36fa23))
- **plugins-runtime:** add new events 'contentsave' and 'shapechange', changed on/off signatures ([2b8a76b](https://github.com/penpot/penpot-plugins/commit/2b8a76b))
- **plugins-runtime:** add detach shape from component method ([ff488d4](https://github.com/penpot/penpot-plugins/commit/ff488d4))
- **plugins-runtime:** add API to access to prototypes ([a554775](https://github.com/penpot/penpot-plugins/commit/a554775))
- **plugins-runtime:** add method for pages ([9a9b33a](https://github.com/penpot/penpot-plugins/commit/9a9b33a))
- **plugins-types:** expose new attributes ([9ce45a2](https://github.com/penpot/penpot-plugins/commit/9ce45a2))

### 🩹 Fixes

- typo checkox > checkbox ([877a3f2](https://github.com/penpot/penpot-plugins/commit/877a3f2))
- avoid plugin location question ([b4c6165](https://github.com/penpot/penpot-plugins/commit/b4c6165))
- add files so no unexpected when creating new plugin ([ef5629a](https://github.com/penpot/penpot-plugins/commit/ef5629a))
- eslint migration to ESM docs ([249ea62](https://github.com/penpot/penpot-plugins/commit/249ea62))
- fix runtime version ([95afbf3](https://github.com/penpot/penpot-plugins/commit/95afbf3))
- horizontal scroll height on plugins modal ([08f989a](https://github.com/penpot/penpot-plugins/commit/08f989a))
- **contrast-plugin:** update colors when shape change ([8ce04d3](https://github.com/penpot/penpot-plugins/commit/8ce04d3))
- **docs:** add missing variant on destructive button ([9fa96e9](https://github.com/penpot/penpot-plugins/commit/9fa96e9))
- **plugin-types:** readonly PenpotShapeBase width & height ([415284f](https://github.com/penpot/penpot-plugins/commit/415284f))
- **plugins-runtime:** remove plugin event listener on close ([2138985](https://github.com/penpot/penpot-plugins/commit/2138985))
- **plugins-runtime:** fix problem with types in test ([17db173](https://github.com/penpot/penpot-plugins/commit/17db173))
- **styles:** input, button & select worksans font family ([1b9d3b2](https://github.com/penpot/penpot-plugins/commit/1b9d3b2))

### ❤️ Thank You

- alonso.torres
- Juanfran @juanfran
- María Valderrama @mavalroot
- Marina López @cocotime
- Xaviju

## 0.9.0 (2024-07-10)

### 🚀 Features

- change permissions names ([99126f8](https://github.com/penpot/penpot-plugins/commit/99126f8))
- stop offering icons in the style library ([5a219e9](https://github.com/penpot/penpot-plugins/commit/5a219e9))
- new publish script ([5114e78](https://github.com/penpot/penpot-plugins/commit/5114e78))
- **plugin-types:** update API types ([bffa467](https://github.com/penpot/penpot-plugins/commit/bffa467))
- **plugins-runtime:** update selection ([f36fa23](https://github.com/penpot/penpot-plugins/commit/f36fa23))
- **plugins-types:** expose new attributes ([9ce45a2](https://github.com/penpot/penpot-plugins/commit/9ce45a2))

### 🩹 Fixes

- typo checkox > checkbox ([877a3f2](https://github.com/penpot/penpot-plugins/commit/877a3f2))
- avoid plugin location question ([b4c6165](https://github.com/penpot/penpot-plugins/commit/b4c6165))
- fix runtime version ([2401a77](https://github.com/penpot/penpot-plugins/commit/2401a77))
- **styles:** input, button & select worksans font family ([1b9d3b2](https://github.com/penpot/penpot-plugins/commit/1b9d3b2))

### ❤️ Thank You

- alonso.torres
- Juanfran @juanfran
- Marina López @cocotime
- Xaviju @xaviju
