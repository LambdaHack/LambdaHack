"""The controls of the slow make targets -- the page gate, the tail-call build,
the doctest count, the ANSI, SDL and nodeBench smokes, the save lock's playtest
and the reactor driver -- and of the test suites' cases, whose mutants want a
rebuild or ts-src's packages, as mutants their own runs must catch.

Read by `selftest-mutants.py tools/mutants-deep.py`, on demand rather than by
`check-all tools`, which tests only that each mutant still applies: each judge
is one of those targets, a run of the reactor driver or the page gate's orphan
case, or the cases a tasty or vitest pattern selects in one test executable or
test file, for one mutant under strace, in a shared clone of the repository,
which builds what the target needs and runs it, so a replay takes long, and like
the targets it runs unsandboxed; and without -j, since two page gates at once
contend for the gate's fixed ports. Replay it when a target, or what it runs,
changes in a way these could see. The clone carries the working tree's edits to
tracked files and no untracked file, so a new file is tracked first, and no edit
may land while it runs.

Each judge seeds its copy with what it needs of this checkout's: the wasm and
native ones with the build of their platform, the page gate's and the tail-call
build's with build-wasm-tailcall's instead, the wasm and TypeScript ones with
ts-src's packages and each one that builds with cabal.project.local, under which
the builds it copies were made, so that only what a mutant touches is rebuilt;
`{root}` names this checkout's tools/, not the copy's.
"""

COPY = 'clone'
SIBLINGS = []
TIMEOUT = 3600

TOP = 'top=$(git -C {dir} rev-parse --show-toplevel) && cd "$top" && '
PACKAGES = ('cp -a {root}/../ts-src/node_modules ts-src/ && '
            'touch ts-src/node_modules/.npm-ci || exit 2; ')


# What copies this checkout's build of a platform, lying in dist, and the
# configuration it was made under. Each seed below ends the judge at 2 where any
# of it fails.
def copied(dist, platform):
    return (TOP + 'd=' + dist + ' && mkdir -p $d/build && '
            'cp -a {root}/../$d/packagedb $d/ && '
            'cp -a {root}/../$d/build/' + platform + ' $d/build/ && '
            'cp {root}/../cabal.project.local . ')


WASM = copied('dist-newstyle', 'wasm32-wasi') + '&& ' + PACKAGES
WASM_TAILCALL = (copied('dist-newstyle/tailcall', 'wasm32-wasi') + '&& '
                 + PACKAGES)
NATIVE = copied('dist-newstyle', 'x86_64-linux') + '|| exit 2; '
TS = TOP + PACKAGES


# A build step, its output in build.log and shown only where it fails, which
# ends the judge at 2.
def built(cmd):
    return cmd + ' > build.log 2>&1 || { cat build.log; exit 2; }; '


# What leaves in $W the binary of a wasm component and in jsffi.mjs its glue, as
# the Makefile's recipes post-link it.
def postlinked(component):
    return ('W=$(wasm32-wasi-cabal list-bin ' + component +
            ' --enable-optimization) && '
            '~/.ghc-wasm/wasm32-wasi-ghc/lib/post-link.mjs --input "$W" '
            '--output jsffi.mjs')


# The run whose status is the verdict, its output in judge.log and shown: exit 0
# where it passed, 1 where the log holds the line a failure of its own prints,
# which `grep` matches by the pattern `failed`, and 2 otherwise.
def verdict(run, failed, grep='grep -q'):
    return (run + ' > judge.log 2>&1; s=$?; cat judge.log; '
            'if [ $s -eq 0 ]; then exit 0; '
            'elif ' + grep + " '" + failed + "' judge.log; then exit 1; "
            'else exit 2; fi')


# make exits 2 whenever a recipe fails, which selftest-mutants.py reads as a run
# that did not happen, and its message carries the recipe's own status: so the
# judge exits 1 only where the target itself failed, with `status`, and 2 where
# the seeding, the build before it or a prerequisite did.
def judge(seed, target, build='', status=1):
    return (seed + build
            + verdict('make ' + target, target + '] Error %d$' % status))


PAGE_GATE = judge(WASM_TAILCALL, 'page-gate')
# build-wasm-tailcall ends at 2 where it refuses the toolchain, and a build that
# fails ends it at cabal's 1.
TAILCALL_BUILD = judge(WASM_TAILCALL, 'build-wasm-tailcall', status=2)
# The case of page-gate-06, which runs the gate over a blank page of its own and
# exits 0 where the gate left no process of its run, 1 where it left one and 2
# where the run did not happen: it needs only ts-src's packages.
ORPHANS = TS + 'bash tools/page-gate-orphans/run.sh'
TEST_REACTOR = judge(WASM, 'test-reactor')
# The reactor driver, which exits 0 where its run passed and 1 where it failed,
# under --frontendNull given the arguments named, on the binary make build-wasm
# builds: exit 0 where it exited with `must`, 1 where with the other of the two,
# and 2 otherwise, as where the seeding, the build or the post-link failed or
# the run did not happen.
def driver(args, must):
    return (WASM + built('make build-wasm')
            + '. ~/.ghc-wasm/env && ' + postlinked('exe:LambdaHack')
            + ' || exit 2; '
            'node ts-src/run-wasm-game.mjs "$W" jsffi.mjs --frontendNull ' +
            args + '; '
            'case $? in %d) exit 0;; %d) exit 1;; *) exit 2;; esac'
            % (must, 1 - must))


# Given an argument lhStart's parse refuses, which ends in ExitFailure 1, the
# driver must fail the run.
REACTOR_REFUSED = driver('--stopAfterFrames notanumber', 1)
# Given --help, which ends in exitWith ExitSuccess, the driver must pass the
# run.
REACTOR_HELP = driver('--help', 0)
# make doctest builds inside its recipe, so a failed build would end in the
# target's own Error 1, and smokeANSI, smokeSdl and testLostPicture run the
# binary they find and build nothing: the judge of each builds first.
DOCTEST = judge(NATIVE, 'doctest', built('cabal build'))
SAVE_LOCK = judge(NATIVE, 'testSaveLock', built('cabal build exe:LambdaHack'))
SMOKE_ANSI = judge(NATIVE, 'smokeANSI', built('cabal build exe:LambdaHack'))
SMOKE_SDL = judge(NATIVE, 'smokeSdl', built('cabal build exe:LambdaHack'))
LOST_PICTURE = judge(NATIVE, 'testLostPicture',
                     built('cabal build exe:LambdaHack'))
# smokeNodeBench builds the reactor through its prerequisite build-wasm, so
# a failed build is that target's error and the judge's 2; a game its timeout
# kills fails the target with timeout's own status, 124.
SMOKE_NODE = judge(WASM, 'smokeNodeBench')
SMOKE_NODE_BOUND = judge(WASM, 'smokeNodeBench', status=124)


# The cases the tasty pattern selects in the test executable named, built
# natively or, for wasm, built and run as `make test-wasm` builds and runs it:
# exit 0 where tasty passed, a pattern selecting no case included, 1 where it
# reported a failed case or, given `every`, the number of cases the pattern
# selects, where every one of them failed, and 2 otherwise, as where the seeding
# or the build failed or tasty could not parse the pattern.
def tasty(component, pattern, wasm=False, every=None):
    if wasm:
        cabal = '. ~/.ghc-wasm/env && wasm32-wasi-cabal'
        opts = ' --enable-optimization'
        run = (postlinked(component)
               + ' && node ts-src/run-wasm-test.mjs "$W" jsffi.mjs')
    else:
        cabal, opts = 'cabal', ''
        run = '"$(cabal list-bin ' + component + ')"'
    return ((WASM if wasm else NATIVE)
            + built(cabal + ' build ' + component + opts)
            + verdict("{ " + run + " -p '" + pattern + "'; }",
                      ' tests failed ' if every is None
                      else '^%d out of %d tests failed ' % (every, every)))


# A save written by the test executable under strace: exit 0 where the file was
# synced to the disk, 1 where it was not and 2 where the run did not happen.
SYNCED = (NATIVE + built('cabal build test')
          + 'strace -f -o strace.log -e trace=fsync "$(cabal list-bin test)"'
          ' -p \'$NF == "encodeEOF then strictDecodeEOF returns the value'
          ' saved"\' || exit 2; grep fsync strace.log')


# The rows of placementTests in test/OverlayLayoutUnitTests.hs, numbered from 1
# as its haddock numbers them; and the judge of the rows named, 1 only where
# every one of them failed.
PLACEMENT = [
    'propCutoff: a pen short of the last column goes on',
    'propCutoff: a pen at the last column stops',
    'propFit: a chunk narrower than the rest of the row fits',
    'propFit: a chunk exactly as wide as the rest of the row fits',
    'propFit: an overrun is cut a cell short, raising the marker',
    'propFit: an all-space overrun is cut at the edge, no marker',
    'propFit: a cut chunk ends its line',
    'propFit: a cell and a pixel left cut one pixel wide',
]


def placement(*rows):
    return tasty('test', ' || '.join('$NF == "%s"' % PLACEMENT[r - 1]
                                     for r in rows), every=len(rows))


# The cases the vitest pattern selects in one file of ts-src's suite, the file
# named from the repository's root, so that --changed sees an edit of it, with
# ts-src's packages seeded and nothing built: exit 0 where vitest passed, a
# pattern selecting no case included, 1 where it reported a failed case, and 2
# otherwise, as where the seeding failed or the file could not be loaded.
# vitest starts in ts-src: from the root it loads no file that asks for jsdom.
def vitest(path, pattern):
    return (TS + 'set -- ' + path + ' && cd ts-src && '
            + verdict('node_modules/.bin/vitest run "$top/$1"'
                      + " -t '" + pattern + "'",
                      ' Tests +[0-9]+ failed', 'grep -qE'))


# The case of test/SaveUnitTests.hs that the interrupted cycle's mutants fail,
# natively and under wasm.
SAVE_INTERRUPTED = 'an interrupted cycle leaves the previous file intact'
# The case that the mutants of the move aside fail.
SAVES_ASIDE = ('saves moved aside are restored by dropping the prefix from'
               ' their names')


MUTANTS = [
    # The site without the binary: no frame arrives, so the frame assertions and
    # the key assertions after them fail.
    ('page gate: the site without LambdaHack.wasm', '../Makefile',
     '\tnode ts-src/hash-names.mjs "$(1)"\n',
     '\tnode ts-src/hash-names.mjs "$(1)" && rm "$(1)"/LambdaHack.*.wasm\n',
     PAGE_GATE),
    # The WASI shim built with its options left out, as before the fix of
    # loader-02: its debug logger is on, so the page logs `wasi: 0 0` and
    # `wasi: 1 11` at startup.
    ("page gate: the WASI shim's debug logger on again",
     '../ts-src/src/loader.ts',
     '  const wasi = new WASI(["LambdaHack", ...options.args], [], fds, {\n'
     '    debug: false,\n'
     '  });\n',
     '  const wasi = new WASI(["LambdaHack", ...options.args], [], fds);\n',
     PAGE_GATE),
    # No '?': the insert-coin self-play goes on painting, so the screen never
    # goes quiet, where an earlier form of the assertion, a hash changed after
    # the key, passed.
    ("page gate: the '?' press removed", '../ts-src/page-gate.mjs',
     '    await press("?");\n', '', PAGE_GATE),
    # A sync export that leaves the threads it wakes unscheduled: on the quiet
    # screen nothing else enters the RTS, so Escape changes nothing.
    ('page gate: syncExport without its scheduler run',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     '  Ex.handle reportException body\n  rts_scheduleWork\n',
     '  Ex.handle reportException body\n', PAGE_GATE),
    # The browser without the multi-font capability, as before 2.4: its frames
    # carry no overlays, so the overlay assertion fails.
    ('page gate: the browser without the multi-font capability',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     'supportsMultiFont = True\n', 'supportsMultiFont = False\n', PAGE_GATE),
    # The canvas opaque again, as before the fix of terminal-02: both browsers
    # draw its text with subpixel antialiasing, so the HUD's map font holds
    # colours no palette colour blends to with the background, at 1:1 and 2:1.
    ('page gate: the canvas opaque again', '../ts-src/src/terminal.ts',
     '  const ctx = canvas.getContext("2d")!;\n',
     '  const ctx = canvas.getContext("2d", { alpha: false })!;\n', PAGE_GATE),
    # A face whose file fails to load never counted down: the frames held for
    # the faces go unpainted, so a load without the overlay fonts' files warns
    # and draws no overlay text.
    ('page gate: a failed font load holding the frames',
     '../ts-src/src/terminal.ts',
     '        .catch((e: unknown) =>\n'
     '          console.warn(`[lh] font ${spec.file} failed to load`, e),\n'
     '        )\n'
     '        .finally(() => {\n',
     '        .catch((e: unknown) => {\n'
     '          console.warn(`[lh] font ${spec.file} failed to load`, e);\n'
     '          throw e;\n'
     '        })\n'
     '        .then(() => {\n', PAGE_GATE),
    # A face whose file fails to load releases its frames without a word, so
    # the load without the overlay fonts' files draws overlay text and warns
    # of nothing.
    ('page gate: a failed font load not warned of',
     '../ts-src/src/terminal.ts',
     '          console.warn(`[lh] font ${spec.file} failed to load`, e),\n',
     '          e,\n', PAGE_GATE),
    # The page loading a game that cannot save, its storage denied, the player
    # left with the banner over an empty screen.
    ('page gate: a page denied its storage not saying so',
     '../ts-src/src/loader.ts',
     '    : !options.benchmark && !hasStorage(() => localStorage)\n',
     '    : false\n', PAGE_GATE),
    # The game given its keys after its end, too: lhKey keeps F5 from the
    # browser.
    ('page gate: an ended game still taking the keys',
     '../ts-src/src/loader.ts',
     '      if (playing) lh.lhKey(e);\n',
     '      lh.lhKey(e);\n', PAGE_GATE),
    # No listener for the errors that nothing on the page catches: the planted
    # throw leaves the banner as it was.
    ('page gate: a fault on a later tick not told',
     '../ts-src/src/loader.ts',
     '  const fault = uncaughtError(window).catch((e: unknown) =>\n',
     '  const fault = uncaughtError(new EventTarget()).catch((e: unknown) =>\n',
     PAGE_GATE),
    # The glue left able to enter the reactor of a game that has ended: after the
    # planted throw its scheduler goes on.
    ('page gate: a crashed game running on', '../ts-src/src/loader.ts',
     '    for (const name in importExports) importExports[name] = () => {};\n',
     '', PAGE_GATE),
    # The server's refusal of the wasm not looked at: the banner speaks of
    # a malformed module and not of the file.
    ("page gate: a missing file's error page compiled",
     '../ts-src/src/loader.ts',
     '  return r.ok ? r :', '  return r ? r :', PAGE_GATE),
    # A download of the wasm that breaks off told in the browser's words alone.
    ('page gate: a download that breaks off naming no file',
     '../ts-src/src/loader.ts',
     '        await file.arrayBuffer().catch(cannotLoad(url)),\n',
     '        await file.arrayBuffer(),\n', PAGE_GATE),
    # The failed import of the glue swallowed: the banner tells of a value that
    # is not a function.
    ('page gate: the missing glue not told', '../ts-src/src/loader.ts',
     '    import("./ghc_wasm_jsffi.mjs"),\n',
     '    import("./ghc_wasm_jsffi.mjs").catch(() => ({})),\n', PAGE_GATE),
    # The page deployed under fixed names.
    ('page gate: the scripts and the wasm without hashes in their names',
     '../Makefile',
     '\tnode ts-src/hash-names.mjs "$(1)"\n', '\ttrue\n', PAGE_GATE),
    # The canvas in fullscreen laid out as in a window, its cells of 16 pixels
    # and not of the fit's.
    ('page gate: fullscreen at the scale of a window',
     '../ts-src/src/terminal.ts',
     '    if (!full) return { scale: fontScale, unit: ratio };\n',
     '    if (!full || full) return { scale: fontScale, unit: ratio };\n',
     PAGE_GATE),
    # The canvas in fullscreen shown by the page's CSS at another size than its
    # own.
    ('page gate: fullscreen stretching the canvas',
     '../GameDefinition/index.html',
     '        height: max-content;\n',
     '        height: max-content;\n        transform: scale(1.01);\n',
     PAGE_GATE),
    # The button not pressed again: the page stays in fullscreen.
    ('page gate: fullscreen not left', '../ts-src/page-gate.mjs',
     '    await pressButton();\n    const back = await waitFor(\n',
     '    const back = await waitFor(\n', PAGE_GATE),
    # The check looking for a flag that no GHC's settings have, as the stock
    # GHC's lack the one of the tail calls: the build refuses the toolchain.
    ('tail-call build: a toolchain without the flag', '../Makefile',
     'grep -qs -- -mtail-call ', 'grep -qs -- -mtail-callX ', TAILCALL_BUILD),
    # Every child in the gate's own process group: the exit handler's kill of
    # each child's group finds none, so every variant leaves the server and the
    # browsers running.
    ("page gate orphans: the children in the gate's process group",
     '../ts-src/page-gate.mjs',
     '  const child = spawn(command, args, { ...options, detached: true });\n',
     '  const child = spawn(command, args, options);\n', ORPHANS),
    # SIGINT and SIGTERM left to their defaults: the gate dies of either with
    # no exit handler run, so the sigint and sigterm variants leave every child
    # running.
    ('page gate orphans: SIGINT and SIGTERM not ending the run',
     '../ts-src/page-gate.mjs',
     'for (const s of ["SIGINT", "SIGTERM"]) process.on(s, () => blocked(s));\n',
     '', ORPHANS),
    # No '?' through lhKey: the self-play goes on painting, so the stream never
    # stops, as in the page gate's twin above.
    ("test-reactor: the '?' key not sent", '../ts-src/run-wasm-game.mjs',
     '  if (lh.lhKey(help) instanceof Promise) fail("lhKey is not a sync'
     ' export");\n'
     '  if (help.prevented !== 1 || help.stopped !== 1) {\n'
     '    fail(\n'
     '      `lhKey left \'?\' to the browser: preventDefault ${help.prevented}`'
     ' +\n'
     '        ` times, stopPropagation ${help.stopped} times`,\n'
     '    );\n'
     '  }\n'
     '  ok("lhKey takes \'?\' from the browser before it returns");\n',
     '', TEST_REACTOR),
    # The driver's match for threadDelay's import finding none: the run fails.
    ("test-reactor: threadDelay's import not found",
     '../ts-src/run-wasm-game.mjs',
     '    k.includes("GHCziInternalziWasmziPrimziConcziInternal"),\n',
     '    k.includes("GHCziInternalziWasmziPrimziConcziInternalX"),\n',
     TEST_REACTOR),
    # The page gate's scheduler mutant, judged by the driver: once the stream
    # stops, an event on the quiet screen repaints nothing.
    ('test-reactor: syncExport without its scheduler run',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     '  Ex.handle reportException body\n  rts_scheduleWork\n',
     '  Ex.handle reportException body\n', TEST_REACTOR),
    # lhKey's Shift flag false under Ctrl again, as Wasm-02 records: Ctrl and
    # Shift with the numpad's '/' reaches C-/ in place of C-?.
    ("test-reactor: lhKey's Shift flag as Shift held alone",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     '      key = K.keyTranslateWeb (fromJSString jsKey) modShift\n',
     '      key = K.keyTranslateWeb (fromJSString jsKey)'
     ' (modifier == K.Shift)\n', TEST_REACTOR),
    # Every frame saved under --printEachScreen again, as Wasm-03 records:
    # the release past a menu label repaints the menu unchanged and saves a
    # screenshot the driver does not count.
    ('test-reactor: a screenshot of every frame under --printEachScreen',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     '    unless (curFrame == prevFrame) $ do\n',
     '    unless False $ do\n', TEST_REACTOR),
    # A time bound shorter than the first game, which has to end it.
    ('test-reactor: the first game past the time bound', '../Makefile',
     'NODEBENCHTIMEOUT=600\n', 'NODEBENCHTIMEOUT=0.1\n', TEST_REACTOR),
    # A rejection of lhStart's promise no longer failing the run under
    # --frontendNull: the run whose argument the game's parse refuses, which
    # ends in ExitFailure 1, passes.
    ('driver under --frontendNull: a rejection of lhStart not failing the run',
     '../ts-src/run-wasm-game.mjs',
     '    fail(`lhStart rejected with ${e}`);\n', '', REACTOR_REFUSED),
    # lhStart rejecting its promise for a clean exit, its catch of ExitSuccess
    # gone: the run given --help, which ends in one, fails.
    ('driver under --frontendNull: lhStart without its catch of ExitSuccess',
     '../GameDefinition/Main.hs',
     'lhStart = main `Ex.catch` \\case\n'
     '  ExitSuccess -> return ()\n'
     '  e -> Ex.throwIO e\n',
     'lhStart = main\n', REACTOR_HELP),
    # A repl that runs nothing and exits 0, which doctest's own exit status
    # cannot tell from a pass: no run prints an example count.
    ('doctest: a repl that runs nothing', '../Makefile',
     '--with-repl=doctest ', '--with-repl=true ', DOCTEST),
    # Every count read as 0, as the libraries holding no example print it:
    # lib:LambdaHack's, which holds them all, must not be.
    ('doctest: every count read as 0', '../Makefile',
     "'s/.*Examples: \\([0-9]*\\) .*/\\1/p'",
     "'s/.*Examples: \\([0-9]*\\) .*/0/p'", DOCTEST),
    # A game that quits at its first frame, with exit status 0: the frame count
    # of the benchmark report falls short of --stopAfterFrames.
    ('smokeANSI: a game that stops at frame 1', '../Makefile',
     '--stopAfterFrames $(SMOKEFRAMES) ', '--stopAfterFrames 1 ', SMOKE_ANSI),
    ('smokeNodeBench: a game that stops at frame 1', '../Makefile',
     '--stopAfterFrames $(SMOKEFRAMES) ', '--stopAfterFrames 1 ', SMOKE_NODE),
    # A time bound shorter than the game.
    ('smokeNodeBench: a game past the time bound', '../Makefile',
     'NODEBENCHTIMEOUT=600\n', 'NODEBENCHTIMEOUT=0.1\n', SMOKE_NODE_BOUND),
    # Fullscreen drawn in the fonts loaded for a window: the picture leaves
    # the wider screen unfilled, and Sdl.hs's startup assertion ends the first
    # fullscreen run.
    ('smokeSdl: SDL fullscreen in the fonts of a window',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Sdl.hs',
     '        fonts <- loadFonts soptions fontScale\n',
     '        fonts <- loadFonts soptions sallFontsScale\n', SMOKE_SDL),
    # The cell rounded to the nearest even size: the picture is wider than
    # the last screen alone, and the same assertion ends the last run.
    ('smokeSdl: SDL fullscreen in cells rounded to nearest',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Fonts.hs',
     '    intToDouble (2 * floor (scale * intToDouble cellSize / 2))\n',
     '    intToDouble (2 * round (scale * intToDouble cellSize / 2))\n',
     SMOKE_SDL),
    # Sdl-03 put back: SDL's word that the picture was lost passed over.
    ('lost picture: the event passed over',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Sdl.hs',
     '            writeIORef pictureLostRef True\n',
     '            return ()\n', LOST_PICTURE),
    # The other half of Sdl-03: a redraw throwing that word away.
    ('lost picture: the event thrown away at the end of a redraw',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Sdl.hs',
     '        SDL.Raw.Event.flushEvent SDL.Raw.Enum.SDL_WINDOWEVENT\n',
     '        SDL.Raw.Event.flushEvents minBound maxBound\n', LOST_PICTURE),
    # A redraw at the event itself: no frame is drawn where each picture is
    # lost, and the last game of testLostPicture ends at its time bound.
    ('lost picture: a redraw ahead of the frames',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Sdl.hs',
     '            writeIORef pictureLostRef True\n',
     '            redraw\n', LOST_PICTURE),
    # Sdl-04 put back: the fonts not fitted again to the size of the screen.
    ('moved window: the picture not fitted again',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Sdl.hs',
     '        if fullscreen\n', '        if False\n', LOST_PICTURE),
    # The stub suite's width left at the hack's initial 80, the game's,
    # as UnitTestHelpers-02 records the harness once did for a test run
    # alone: AS7's fixture, 4 wide, is refused by executorCli's assertion.
    ("test: main leaving the Point width at the game's",
     '../test/Spec.hs', '  setSpeedupHackXSize stubWidth\n', '',
     tasty('test', '$NF == "contract AS7: promptGetKey draws a HUD frame on'
           ' the stub board"')),
    # A click on the message line taken for one on the map: the point is in row
    # -1, which Point's assertion refuses.
    ('pickPoint: a click outside the map picking a square',
     '../engine-src/Game/LambdaHack/Client/UI/HandleHelperM.hs',
     '  return $! if insideP (0, 0, rWidthMax - 1, rHeightMax - 1) p\n',
     '  return $! if True\n', tasty('test', 'picks no square')),
    # SDL's key table made to differ from the browser's on one key more.
    ("keys: SDL's slash the same with Shift",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Sdl.hs',
     "  KeycodeSlash -> if shiftPressed then K.Char '?' else K.Char '/'\n",
     "  KeycodeSlash -> K.Char '/'\n",
     tasty('test', "agree on a US keyboard")),
    # MonadClientUI-01 put back: getFontSetup resolving the fonts at every
    # call, which without the font table fails with "Font not defined".
    ('fonts: getFontSetup resolving the fonts at every call',
     '../engine-src/Game/LambdaHack/Client/UI/MonadClientUI.hs',
     '                  && Frontend.hasAuxiliaryFonts soptions\n',
     '                  && either error (isJust . Frontend.cfAuxiliary)\n'
     '                            (Frontend.resolveFonts soptions)\n',
     tasty('test', 'getFontSetup reads the fontset')),
    # hasAuxiliaryFonts reading the bitmap map font's name for the proportional
    # one: the fontset naming no auxiliary font then reads as naming them.
    ('fonts: hasAuxiliaryFonts reading the wrong font of the fontset',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Fonts.hs',
     '    Just fontset -> not $ T.null $ fontPropRegular fontset\n',
     '    Just fontset -> not $ T.null $ fontMapBitmap fontset\n',
     tasty('test', 'hasAuxiliaryFonts says what resolveFonts resolves')),
    # The shipped config's fontset 8x8x naming a map font [fonts] lacks: the
    # startup's assertion over the shipped config fails the case that parses
    # it, as it fails every startup.
    ('fonts: the shipped config naming an undefined font',
     '../GameDefinition/config.ui.default',
     'fontMapBitmap = "8x8xBitmap", ', 'fontMapBitmap = "8x8xBitmapX", ',
     tasty('test', '$NF == "validateFonts finds no offence in the shipped'
                   ' config"')),
    # The picture allowed to be a pixel wider than the output.
    ('fonts: the fullscreen picture allowed a pixel over',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Fonts.hs',
     '     | drawnW > intToDouble outputW || drawnH',
     '     | drawnW > intToDouble outputW + 1 || drawnH',
     tasty('test', 'a pixel over the output exceeds it')),
    # Monospace text one column wider, which only the multi-font setup lays text
    # out in: the multi-font goldens of help, history and the item's description
    # fail, every single-font one standing.
    ('goldens: monospace text one column wider',
     '../engine-src/Game/LambdaHack/Client/UI/Overlay.hs',
     'textSize MonoFont l = length l\n',
     'textSize MonoFont l = length l + 1\n', tasty('test-game', '/fe-golden/')),
    # The browser's history screen offering the key that dumps it to a file, as
    # the native one does: the browser's history goldens fail under wasm.
    ("goldens: the dump key in the browser's history",
     '../engine-src/Game/LambdaHack/Client/UI/HandleHumanLocalM.hs',
     '#ifndef USE_WASMFILE\n'
     "        : K.mkChar '.'\n",
     "#if 1\n        : K.mkChar '.'\n",
     tasty('test-game', '/fe-golden: history/', wasm=True)),
    # Heroes one HP hardier, starting the state goldens' games with more.
    ('goldens: heroes with one more HP',
     '../GameDefinition/Content/ItemKindActor.hs',
     'AddSkill SkMaxHP 80  -- partially from clothes and first aid\n',
     'AddSkill SkMaxHP 81  -- partially from clothes and first aid\n',
     tasty('test-game', '/fe-golden: the state/')),
    # HSFile-01 put back: the text written in the locale encoding, which
    # under code page 1251 cannot encode the case's e-acute, so the write
    # stops there and leaves no file.
    ('file: tryWriteFile in the locale encoding',
     '../engine-src/Game/LambdaHack/Common/HSFile.hs',
     '        hSetEncoding h utf8\n        T.hPutStr h content\n',
     '        T.hPutStr h content\n',
     tasty('test', 'tryWriteFile writes whole a text the locale encoding'
                   ' lacks')),
    # readFile without its fallback to the locale encoding: a file in code
    # page 1252, as earlier versions wrote one, fails to decode as UTF-8.
    ('file: readFile without its fallback',
     '../engine-src/Game/LambdaHack/Common/HSFile.hs',
     '                        (\\(_ :: Ex.IOException) -> T.readFile path)\n',
     '                        (\\(e :: Ex.IOException) -> Ex.throwIO e)\n',
     tasty('test', 'readFile reads a file earlier versions wrote in a code'
                   ' page')),
    # A write the storage refuses taken for one it made: the save is lost and
    # the game goes on.
    ("file: the browser storage's error dropped",
     '../engine-src/Game/LambdaHack/Common/WasmFile.hs',
     '  | js_isError v = do\n',
     '  | False && js_isError v = do\n',
     tasty('test', '$NF == "encodeEOF fails where the write is refused"',
           wasm=True)),
    # The save cycles' collector, each break judged by the case of
    # test/SaveUnitTests.hs it fails. The file written once the server's part
    # is in, before the clients' parts: an interrupted cycle overwrites
    # the previous file, natively and under wasm.
    ('save: the file written before every part is in',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '          complete = all (`EM.member` cycleClients cyc2)'
     ' (cycleFactions cyc2)\n',
     '          complete = True\n',
     tasty('test', '$NF == "' + SAVE_INTERRUPTED + '"')),
    ('save: the file written before every part is in, under wasm',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '          complete = all (`EM.member` cycleClients cyc2)'
     ' (cycleFactions cyc2)\n',
     '          complete = True\n',
     tasty('test', '$NF == "' + SAVE_INTERRUPTED + '"', wasm=True)),
    # The file written once any client's part is in with the server's: it
    # appears before the last part where that is a client's.
    ("save: the file written once any client's part is in",
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '          complete = all (`EM.member` cycleClients cyc2)'
     ' (cycleFactions cyc2)\n',
     '          complete = not $ EM.null $ cycleClients cyc2\n',
     tasty('test', '$NF == "the parts may arrive in any order, and no file'
                   ' appears until the last"')),
    # A part of any cycle stored in the pending one: a superseded cycle's
    # late part goes into the newer cycle's file.
    ("save: a superseded cycle's part accepted",
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '    Just cyc | newest == gen -> do\n',
     '    Just cyc -> do\n',
     tasty('test', '$NF == "a part of a superseded cycle is ignored"')),
    # The move aside leaving the file in place, where the next start
    # restores it again.
    ('save: the file left in place by the move aside',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '  mapM_ (\\p -> renameFile p $ bkpPath p) present\n',
     '  return ()\n',
     tasty('test', '$NF == "' + SAVES_ASIDE + '"')),
    # The move aside leaving the previous save, which the next start restores.
    ('save: the previous save left in place by the move aside',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '  mapM_ (\\p -> renameFile p $ bkpPath p) present\n',
     '  mapM_ (\\p -> renameFile p $ bkpPath p) $ filter (== path) present\n',
     tasty('test', '$NF == "' + SAVES_ASIDE + '"')),
    # A save that an earlier crash moved aside not left there: it may be the only
    # one that still plays, where only the other was put back.
    ('save: a crash taking away a save moved aside earlier',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '  mapM_ (\\p -> renameFile p $ bkpPath p) present\n',
     '  earlier <- filterM doesFileExist $ map bkpPath [path, previousPath path]\n'
     '  mapM_ (\\p -> renameFile p $ p <.> "gone") earlier\n'
     '  mapM_ (\\p -> renameFile p $ bkpPath p) present\n',
     tasty('test', '$NF == "a crash deletes no save that an earlier one moved'
                   ' aside"')),
    # A save renamed into place while the disk may not have it yet.
    ('save: a save not on the disk when it gets its name',
     '../engine-src/Game/LambdaHack/Common/HSFile.hs',
     '       syncToDisk h\n',
     '', SYNCED),
    # A failed write leaving its temporary file: on a full disk closing the file
    # fails, too.
    ('save: the temporary file of a failed write left behind',
     '../engine-src/Game/LambdaHack/Common/HSFile.hs',
     ' its buffer.\n    (\\h -> hClose h `Ex.finally` removeFile tmpPath)\n',
     ' its buffer.\n    (\\h -> hClose h >> removeFile tmpPath)\n',
     tasty('test', '$NF == "encodeEOF leaves no temporary file on a full'
                   ' disk"')),
    # The file replaced in place, no previous save kept.
    ('save: no previous save kept',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '          when exists $ renameFile path $ previousPath path\n',
     '          when exists $ return ()\n',
     tasty('test', '$NF == "a cycle keeps the save it replaces as the'
                   ' previous one"')),
    # A start that finds no newest file starting a new game: a process killed
    # while writing it loses the game.
    ('save: the previous save not tried where the newest is missing',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '    Right Nothing -> (Nothing,) <$> readPrevious\n',
     '    Right Nothing -> return (Nothing, Nothing)\n',
     tasty('test', '$NF == "a save whose write was interrupted leaves the'
                   ' previous one"')),
    # A damaged newest file left in place: the next cycle replaces the previous
    # save with it.
    ('save: a damaged save not moved aside',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '      renameFile path $ unreadablePath path\n',
     '      return ()\n',
     tasty('test', '$NF == "a damaged save is moved aside and the previous'
                   ' one restored and kept"')),
    # A damaged newest file moved to the name a crash uses: it takes the place of
    # another game's save there.
    ('save: a damaged save moved aside as a crash moves it',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     'replaceFileName path $ "unreadable." <> takeFileName path\n',
     'replaceFileName path $ "bkp." <> takeFileName path\n',
     tasty('test', '$NF == "a damaged save moved aside outlasts a crash"')),
    # A refused write failing as the error the backend throws: the server takes
    # it for a crash.
    ('save: a refused write not told from a crash',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     'asNotWritten = Ex.handle (Ex.throwIO . SaveNotWritten)\n',
     'asNotWritten = id\n',
     tasty('test', '$NF == "a write that is refused fails as a save not'
                   ' written"')),
    # Any error during a write taken for a refused write: one in the scores,
    # which are computed only then, would leave in place the save it came from.
    ('save: an error in what is written taken for a refused write',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     'newtype SaveNotWritten = SaveNotWritten Ex.IOException\n',
     'newtype SaveNotWritten = SaveNotWritten Ex.SomeException\n',
     tasty('test', '$NF == "an error in what is written is no failed'
                   ' write"')),
    # The end of the save thread not looked for: the end of the game waits for
    # it to take a save it is past taking.
    ('save: the end waiting on a failed save thread',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '        void $ race (putMVar chanToSave Nothing) (waitCatch a)\n',
     '        putMVar chanToSave Nothing\n',
     tasty('test', '$NF == "a write that is refused is reported with another'
                   ' save waiting"')),
    # The sound previous save moved aside after a failed write: testSaveLock
    # finds none on the disk that was full.
    ('save: a failed write taken for a crash',
     '../GameDefinition/game-src/Implementation/MonadServerImplementation.hs',
     'Just Save.SaveNotWritten{} -> return False\n',
     'Just Save.SaveNotWritten{} ->'
     ' Save.bkpAllSaves corule clientOptions\n',
     SAVE_LOCK),
    # A failed write of the high scores failing as a crash does: testSaveLock
    # finds the save under the bkp. prefix.
    ('save: a failed write of the scores taken for a crash',
     '../engine-src/Game/LambdaHack/Server/MonadServer.hs',
     'liftIO $ Save.asNotWritten $\n',
     'liftIO $\n', SAVE_LOCK),
    # What the file holds taken apart before the versions are compared: a save
    # of another layout is reported as damaged.
    ('save: the version checked after the decoding',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '    (vExe2, parts) <- strictDecodeEOF path\n',
     '    (vExe2, parts@(_, _)) <- strictDecodeEOF path\n',
     tasty('test', '$NF == "a save from another version is refused by its'
                   ' version"')),
    # The lock file taken whether or not another process holds it: the second
    # game of testSaveLock plays on the savefile of the first.
    ('save lock: the lock of another process ignored',
     '../engine-src/Game/LambdaHack/Common/HSFile.hs',
     '        if locked then return $ Just h else do\n',
     '        if locked || True then return $ Just h else do\n', SAVE_LOCK),
    # The lock file inherited by the programs the game starts: one that outlives
    # the game keeps the lock.
    ('save lock: the lock file left open in child processes',
     '../engine-src/Game/LambdaHack/Common/HSFile.hs',
     '        setCloseOnExec . fdFD =<< handleToFd h\n',
     '        return ()\n',
     tasty('test', '$NF == "a program started while the lock is held does not'
                   ' keep it"')),
    # The savefile that overrideCmdline of the config file chooses not locked:
    # the last second game of testSaveLock plays on it.
    ('save lock: the savefile chosen by the config file not locked',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '    && ssavePrefix clientOptions == ssavePrefix cmdlineOptions = id\n',
     '    || True = id\n', SAVE_LOCK),
    # A benchmark, which locks nothing, taken for a holder of the lock.
    ('save lock: no lock after a command line that asks for a benchmark',
     '../engine-src/Game/LambdaHack/Common/Save.hs',
     '  | not (sbenchmark cmdlineOptions)\n',
     '  | True\n',
     tasty('test', '$NF == "the savefile in use is locked, whatever the command'
                   ' line named"')),
    # A copy of a save saved under the prefix of the original, whose lock the
    # game doesn't hold.
    ('save lock: a copy of a save saved over the original',
     '../engine-src/Game/LambdaHack/Server/StartM.hs',
     '                                   , sclientOptions }}\n',
     '                                   }}\n', SAVE_LOCK),
    # The logs emptied at once, as those of the running game are then.
    ("save lock: a refused start emptying the running game's logs",
     '../GameDefinition/Main.hs',
     '          fh <- SIO.openFile (dataDir </> file) SIO.AppendMode\n',
     '          fh <- SIO.openFile (dataDir </> file) SIO.WriteMode\n',
     SAVE_LOCK),
    # The page playing without the lock: the page gate's second tab starts
    # a game on the savefile of the first.
    ('page gate: a second tab playing on the same savefile',
     '../ts-src/src/loader.ts',
     '    navigator.locks,\n', '    undefined,\n', PAGE_GATE),
    # A page restored from the browser's cache playing on over the saves another
    # tab made meanwhile.
    ('page lock: a restored page not comparing the saves',
     '../ts-src/src/save-lock-core.ts',
     '      if (page.saves() === saves) return game;\n',
     '      if (page.saves() !== "") return game;\n',
     vitest('ts-src/src/save-lock-core.test.ts',
            'reloads where another tab changed the saves')),
    # The lock asked for by a page not shown yet, which waits for it in vain.
    ('page lock: a prerendered page not waiting to be shown',
     '../ts-src/src/save-lock-core.ts',
     '    if (!doc.prerendering) ok();\n',
     '    if (doc) ok();\n',
     vitest('ts-src/src/save-lock-core.test.ts',
            'ends when a prerendered page is shown')),
    # The breaks of propCutoff and propFit that placementTests' rows catch, each
    # judged by the rows it fails. The cutoff weakened fails the fifth, the
    # seventh and the eighth by propFit's assertion that a cut chunk ends its
    # line; strengthened, the eighth by propFit's precondition; every other row
    # fails by its comparison.
    ("placement: propCutoff's >= weakened to >",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '  pcurXPx >= (lmWidth lm - 1) * lmBoxSize lm\n',
     '  pcurXPx > (lmWidth lm - 1) * lmBoxSize lm\n', placement(2, 5, 7, 8)),
    ("placement: propCutoff's >= strengthened to pcurXPx + 1 >=",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '  pcurXPx >= (lmWidth lm - 1) * lmBoxSize lm\n',
     '  pcurXPx + 1 >= (lmWidth lm - 1) * lmBoxSize lm\n', placement(1, 8)),
    ("placement: propFit's fit test's <= weakened to <",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '  width | widthRaw <= remaining = widthRaw\n',
     '  width | widthRaw < remaining = widthRaw\n', placement(4)),
    ("placement: propFit's fitting width replaced by remaining",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '  width | widthRaw <= remaining = widthRaw\n',
     '  width | widthRaw <= remaining = remaining\n', placement(3)),
    ("placement: propFit's cut without its - boxSize",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '        | otherwise = remaining - boxSize\n',
     '        | otherwise = remaining\n', placement(5, 7, 8)),
    ("placement: propFit's not allSpace flipped",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '  trimmed = width /= widthRaw && not allSpace\n',
     '  trimmed = width /= widthRaw && allSpace\n', placement(5, 6, 7, 8)),
    ("placement: propFit's all-space cut a cell short",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '        | allSpace = remaining\n',
     '        | allSpace = remaining - boxSize\n', placement(6)),
    # The walk placing a chunk after the cut one, its guard gone from the
    # walk SDL draws through: the seventh row's line gets a second fit, which
    # propFit's precondition refuses.
    ('placement: walkPropLine without its cutoff guard',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     '  go !cur _ | propCutoff lm cur = return ()\n', '', placement(7)),
    # A glyph's offset in its cell rounded the other way, in columns or in rows:
    # each fails both of its cases in offsetTests, a centred glyph's and a
    # cropped one's.
    ('glyph offset: the columns rounded down',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     'glyphOffsetX cellWidth glyphWidth = (cellWidth - glyphWidth) `divUp` 2\n',
     'glyphOffsetX cellWidth glyphWidth = (cellWidth - glyphWidth) `div` 2\n',
     tasty('test', 'glyphOffsetX', every=2)),
    ('glyph offset: the rows rounded up',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/OverlayLayout.hs',
     'glyphOffsetY cellHeight glyphHeight = (cellHeight - glyphHeight) `div` 2'
     '\n',
     'glyphOffsetY cellHeight glyphHeight ='
     ' (cellHeight - glyphHeight) `divUp` 2\n',
     tasty('test', 'glyphOffsetY', every=2)),
    # The browser cropping the odd row of a tall line box off its bottom: only
    # the table that the Haskell suite writes has each such cell.
    ('terminal-core: the odd row cropped off the bottom',
     '../ts-src/src/terminal-core.ts',
     'Math.floor((boxSize - height) / 2)', 'Math.trunc((boxSize - height) / 2)',
     vitest('ts-src/src/terminal-core.test.ts', 'where SDL2 puts a surface')),
    # A proportional text op a pixel right of its fill, so that the fills alone
    # no longer cover every cell the overlays draw over: overlayOps' case
    # pinning each op but a fill to a fill's rectangle fails.
    ('overlay-core: a text op a pixel off its fill',
     '../ts-src/src/overlay-core.ts',
     '        kind: "letters",\n        ...box,\n',
     '        kind: "letters",\n        ...box,\n        x: box.x + 1,\n',
     vitest('ts-src/src/overlay-core.test.ts', 'lays every op but a fill')),
    # overlaidCells visiting every op and not the fills alone: its case over a
    # stroke that lies on no fill gets the stroke's cell back too.
    ('overlay-core: overlaidCells visiting every op',
     '../ts-src/src/overlay-core.ts',
     '    if (op.kind !== "fill") continue;\n', '',
     vitest('ts-src/src/overlay-core.test.ts', 'the other ops skipped')),
    # The p95's rank rounded down: twenty-one samples give the nineteenth, not
    # the twentieth, where twenty give the nineteenth either way.
    ('frame-timing-core: the p95 rank rounded down',
     '../ts-src/src/frame-timing-core.ts',
     'Math.ceil((95 * count) / 100) - 1',
     'Math.floor((95 * count) / 100) - 1',
     vitest('ts-src/src/frame-timing-core.test.ts', 'rounds the rank up')),
    # A paint timed with no submission waiting for it, as a repaint of the last
    # frame at a new device pixel ratio is: a sample from no submission.
    ('frame-timing-core: a paint no submission waits for timed',
     '../ts-src/src/frame-timing-core.ts',
     '      if (pending === null) return;\n', '',
     vitest('ts-src/src/frame-timing-core.test.ts',
            'a paint no submission waits for')),
    # The benchmark mode's game drifted from the Makefile's benchFrontendCrawl,
    # a frame count changed in the copy alone.
    ('url-options-core: the benchmark game off the Makefile\'s',
     '../ts-src/src/url-options-core.ts',
     '  "7000",\n', '  "2000",\n',
     vitest('ts-src/src/url-options-core.test.ts', 'flag for flag')),
    # A value outside ASCII passed on, for the shim to write past the buffer.
    ("url-options-core: a value outside ASCII passed on",
     '../ts-src/src/url-options-core.ts',
     '    if (URL_OPTIONS.has(key) && /[^\\0-\\x7f]/.test(value)) {\n',
     '    if (URL_OPTIONS.has(key) && /[^\\0-\\uffff]/.test(value)) {\n',
     vitest('ts-src/src/url-options-core.test.ts', 'a value outside ASCII')),
    # A second full stop after the message of an error that ends with one.
    ('failure-core: a full stop after a full stop',
     '../ts-src/src/failure-core.ts',
     '  const stop = message.endsWith(".") ? "" : ".";\n',
     '  const stop = ".";\n',
     vitest('ts-src/src/failure-core.test.ts', 'adds no full stop')),
    # A half rounded up, as Math.round leaves it: sizes of 13 at 0.5 and of 14
    # at 0.75, among others, differ from resolveFonts'.
    ('fullscreen-core: a half rounded up',
     '../ts-src/src/fullscreen-core.ts',
     '  return rounded - exact === 0.5 && rounded % 2 === 1'
     ' ? rounded - 1 : rounded;\n',
     '  return rounded;\n',
     vitest('ts-src/src/fullscreen-core.test.ts', 'the rounding of')),
    # The fit in a shorter arithmetic, which rounds otherwise: a cell of 22
    # pixels becomes one of 30, where calculateFontScale makes it one of 28.
    ("fullscreen-core: the fit off calculateFontScale's arithmetic",
     '../ts-src/src/fullscreen-core.ts',
     '    return (2 * Math.floor((scale * cellSize) / 2)) / cellSize;\n',
     '    return (2 * Math.floor(view / cells / 2)) / cellSize;\n',
     vitest('ts-src/src/fullscreen-core.test.ts',
            'calculateFontScale against')),
    # leaveFullscreen calling the exit a browser without the API lacks.
    ('fullscreen: leaving it where there is none',
     '../ts-src/src/fullscreen.ts',
     '  if (!document.fullscreenElement) return;\n',
     '  if (document.fullscreenElement === null) return;\n',
     vitest('ts-src/src/fullscreen.test.ts', 'does nothing in a browser')),
    # The button shown where fullscreen can't be entered.
    ('fullscreen: the button shown where it does nothing',
     '../ts-src/src/fullscreen.ts',
     '  if (!button || !document.fullscreenEnabled) return;\n'
     '  button.hidden = false;\n',
     '  if (!button) return;\n'
     '  button.hidden = false;\n'
     '  if (!document.fullscreenEnabled) return;\n',
     vitest('ts-src/src/fullscreen.test.ts', 'is shown where the browser')),
    # A click on the letterbox left to the browser, which takes the focus off
    # the screen.
    ('fullscreen: a click on the letterbox taking the focus',
     '../ts-src/src/fullscreen.ts',
     '    if (active() && e.target !== button) e.preventDefault();\n',
     '    if (active() && e.target === screen) e.preventDefault();\n',
     vitest('ts-src/src/fullscreen.test.ts', 'moves the focus only')),
    # A held Escape left to the browser, as before the fix of fullscreen-06.
    ('fullscreen: a held Escape not timed by the page',
     '../ts-src/src/fullscreen.ts',
     '      held ??= setTimeout(leaveFullscreen, 2000);\n', '',
     vitest('ts-src/src/fullscreen.test.ts', 'held leaves it')),
    # A repeat that comes as a new press taken for the key let go.
    ('fullscreen: a repeat of Escape taken for its end',
     '../ts-src/src/fullscreen.ts',
     '      clearTimeout(letGo);\n', '',
     vitest('ts-src/src/fullscreen.test.ts', 'repeating as presses')),
    # Escape pressed and let go leaving fullscreen all the same.
    ('fullscreen: Escape let go taken for held',
     '../ts-src/src/fullscreen.ts',
     '    if (e.key === "Escape") letGo = setTimeout(release, 100);\n', '',
     vitest('ts-src/src/fullscreen.test.ts', 'let go sooner stays')),
    # A press on the screen left to the browser as well, as before the fix of
    # terminal-03 and terminal-04.
    ("terminal: the browser's part of a press on the screen",
     '../ts-src/src/terminal.ts',
     '    e.preventDefault();\n'
     '    container.focus({ preventScroll: true });\n',
     '    void e;\n'
     '    container.focus();\n',
     vitest('ts-src/src/terminal-input.test.ts', 'focuses the screen')),
    # The sizes of the text fonts scaled and not rounded: 13 at 1.5 is 19.5.
    ('terminal: the sizes of the fonts unrounded', '../ts-src/src/terminal.ts',
     'spec ? scaleFontSize(scale, spec.size) :',
     'spec ? scale * spec.size :',
     vitest('ts-src/src/terminal-paint.test.ts',
            'in a window follows allFontsScale')),
    # The cell in fullscreen as high as the font, which rounding has left a pixel
    # short of its size: the grid is a size of the cell smaller than fits.
    ("terminal: the font's height for the cell in fullscreen",
     '../ts-src/src/terminal.ts',
     '    const m = mapCell(font, scaling.cell);\n',
     '    const m = mapCell(font);\n',
     vitest('ts-src/src/terminal-paint.test.ts',
            'in fullscreen is the largest that fits')),
    # The viewport taken in whole CSS pixels, as innerWidth gives it: of 220
    # device pixels at a ratio of 3 it leaves 219, and a smaller cell.
    ('terminal: the viewport in whole CSS pixels',
     '../ts-src/src/terminal.ts',
     '      Math.round(width * ratio),\n',
     '      Math.round(Math.round(width) * ratio),\n',
     vitest('ts-src/src/terminal-paint.test.ts',
            'in fullscreen is the largest that fits')),
    # A change of the viewport in fullscreen passed over.
    ('terminal: the canvas not following the viewport',
     '../ts-src/src/terminal.ts',
     '  window.addEventListener("resize", repaint);\n', '',
     vitest('ts-src/src/terminal-paint.test.ts',
            'in fullscreen follows the viewport')),
    # The page handed sizes that allFontsScale has scaled, for it to scale again.
    ("wasm: the fonts' sizes scaled before the page scales them",
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     'show $ snd $ fontFileAndSize cfDefinition', 'show cfSize',
     tasty('test', 'the page is handed', wasm=True)),
    # A tab the browser blocked taken for one it opened: the game says nothing.
    ('wasm: a blocked web link taken for an opened one',
     '../engine-src/Game/LambdaHack/Client/UI/Frontend/Wasm.hs',
     'return w !== null; })(globalThis.open($1))',
     'return true; })(globalThis.open($1))',
     tasty('test', 'openBrowser opens a page', wasm=True)),
    # A cell of no pixels under a font of one: a canvas without a width.
    ('terminal-core: a cell with no lower bound',
     '../ts-src/src/terminal-core.ts',
     'Math.max(1, Math.floor(height / 2))', 'Math.floor(height / 2)',
     vitest('ts-src/src/terminal-core.test.ts', 'is never less than two')),
    # The paint not asking again whether its frame waits for fonts, a frame
    # with overlays having replaced the one it was scheduled for.
    ('terminal: a frame painted before its fonts load',
     '../ts-src/src/terminal.ts',
     '      if (awaitsFaces()) return;\n', '',
     vitest('ts-src/src/terminal-paint.test.ts', 'waits for them also where')),
    # A restored context painted over as if it still held the last frame: only
    # the cells under the overlays come back.
    ('terminal: a restored context not laid out anew',
     '../ts-src/src/terminal.ts',
     '    cols = 0;\n', '',
     vitest('ts-src/src/terminal-paint.test.ts', 'gets the last frame whole')),
    # An overlay's face measured at the size it is drawn at in the case, where
    # its ascent comes out a pixel short: the baseline is a row too high.
    ('terminal-core: a face measured at a small size',
     '../ts-src/src/terminal-core.ts',
     'export const MEASURED_PX = 8000;\n', 'export const MEASURED_PX = 20;\n',
     vitest('ts-src/src/terminal-paint.test.ts', 'measured at a large size')),
    # Firefox taken to have laid the text out at the size it was asked for: its
    # ascents and descents come out a quarter of what they are.
    ("terminal-core: the size that Firefox measured at ignored",
     '../ts-src/src/terminal-core.ts',
     '(tm.emHeightAscent ?? MEASURED_PX) + (tm.emHeightDescent ?? 0)',
     'MEASURED_PX',
     vitest('ts-src/src/terminal-core.test.ts', 'on SDL2.s baseline')),
    # A letter's advance not rounded to 64ths of a pixel before it is rounded to
    # a pixel: one just under a half comes out a pixel narrower than SDL2's.
    ('terminal-core: an advance rounded once',
     '../ts-src/src/terminal-core.ts',
     'pen += Math.round(in64ths(l.advance));\n',
     'pen += Math.round(l.advance);\n',
     vitest('ts-src/src/terminal-core.test.ts', 'rounds to 64ths of a pixel')),
    # The letters at the canvas's fractional advances, along which a line drifts
    # from SDL2's.
    ('terminal-core: the letters not on whole pixels',
     '../ts-src/src/terminal-core.ts',
     'pen += Math.round(in64ths(l.advance));\n', 'pen += l.advance;\n',
     vitest('ts-src/src/terminal-paint.test.ts',
            'puts each letter of proportional text on a whole pixel')),
    # A text as wide as its advances: a last letter whose ink ends past its
    # advance is cropped.
    ("terminal-core: the ink left out of a text's width",
     '../ts-src/src/terminal-core.ts',
     '    right = Math.max(right, pen + Math.ceil(in64ths(l.right)));\n', '',
     vitest('ts-src/src/terminal-core.test.ts', 'a width that holds the ink')),
    # A letter measured with the context centring its text, as the map's glyphs
    # are drawn: half of each letter is taken to reach left of its origin.
    ('terminal: a letter measured centred',
     '../ts-src/src/terminal.ts',
     '    ctx.textAlign = "left";\n    const tm = ctx.measureText(text);\n',
     '    const tm = ctx.measureText(text);\n',
     vitest('ts-src/src/terminal-paint.test.ts',
            'puts each letter of proportional text on a whole pixel')),
    # The movements of the wheel not added up: one too small for a notch is
    # lost.
    ('terminal-core: the small movements of the wheel dropped',
     '../ts-src/src/terminal-core.ts',
     '  const sum = rest * moved > 0 ? rest + moved : moved;\n',
     '  const sum = moved;\n',
     vitest('ts-src/src/terminal-core.test.ts', 'adds small movements up')),
]
