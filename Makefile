play:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix play --dumpInitRngs

shot:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix play --dumpInitRngs --printEachScreen

expose-lore:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix know --newGame 5 --dumpInitRngs --gameMode crawl --knowItems --exposePlaces --exposeItems --exposeActors --showItemSamples --benchmark --noAnim --maxFps 1000

dig-lore:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix know --newGame 5 --dumpInitRngs --gameMode dig --knowItems --exposePlaces --exposeItems --exposeActors --showItemSamples --benchmark --noAnim --maxFps 1000

see-caves:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix know --newGame 5 --dumpInitRngs --gameMode see --knowItems --exposePlaces --exposeItems --exposeActors --showItemSamples --benchmark --noAnim --maxFps 1000

short-caves:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix know --newGame 5 --dumpInitRngs --gameMode short --knowItems --exposePlaces --exposeItems --exposeActors --showItemSamples --benchmark --noAnim --maxFps 1000

configure-debug:
	cabal configure --enable-profiling --profiling-detail=all-functions -fwith_expensive_assertions --disable-optimization

configure-prof:
	cabal configure --enable-profiling --profiling-detail=exported-functions --enable-optimization

# Low delay to display animations swiftly and not bore the public too
# much. Delay can't be lower than 2, because browsers sometimes treat delay 1
# specially and add their extra delay.
create-gif :
	find ~/.LambdaHack/screenshots/ -name 'prtscn*.bmp' -print0 | xargs -0 -r mogrify -format gif
	../gifsicle/src/gifsicle -O3 --careful -d2 --colors 255 --no-extensions --no-conserve-memory -l ~/.LambdaHack/screenshots/prtscn*.gif -o ~/.LambdaHack/screenshots/screenshot.gif

frontendRaid:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --benchMessages --gameMode raid --exposeActors

frontendBrawl:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --gameMode brawl --benchMessages

frontendShootout:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --gameMode shootout

frontendHunt:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --gameMode hunt

frontendFlight:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 3 --dumpInitRngs --automateAll --gameMode flight

frontendZoo:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 2 --dumpInitRngs --automateAll --gameMode zoo --exposeActors

frontendAmbush:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --gameMode ambush

frontendCrawl:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 1 --dumpInitRngs --automateAll --gameMode crawl --exposeItems --exposeActors

frontendCrawlEmpty:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 1 --dumpInitRngs --automateAll --gameMode crawlEmpty --maxFps 100000 --benchmark

frontendCrawlSurvival:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 9 --dumpInitRngs --automateAll --gameMode crawlSurvival --maxFps 100000 --benchmark

frontendSafari:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --gameMode safari --exposeActors

frontendSafariSurvival:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 5 --dumpInitRngs --automateAll --gameMode safariSurvival --exposeActors --maxFps 100000 --benchmark

frontendBattle:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 4 --dumpInitRngs --automateAll --gameMode battle --exposeActors

frontendBattleDefense:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 6 --dumpInitRngs --automateAll --gameMode battleDefense --exposeActors --maxFps 100000 --benchmark

frontendBattleSurvival:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 6 --dumpInitRngs --automateAll --gameMode battleSurvival --exposeActors --maxFps 100000 --benchmark

frontendDefense:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 9 --dumpInitRngs --automateAll --gameMode defense --exposeItems --exposeActors

frontendDefenseEmpty:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 9 --dumpInitRngs --automateAll --gameMode defenseEmpty --maxFps 100000 --benchmark

fastCrawl:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 1 --dumpInitRngs --automateAll --gameMode crawl --exposeItems --exposeActors --showItemSamples --noAnim --maxFps 100000 --benchmark

slowCrawl:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --savePrefix test --newGame 1 --dumpInitRngs --automateAll --gameMode crawl --exposeItems --exposeActors --showItemSamples

# different benchmarks use different arguments
RNGOPTS=--setDungeonRng "SMGen 123 123" --setMainRng "SMGen 123 125"
RNGOPTS1=--setDungeonRng "SMGen 127 123" --setMainRng "SMGen 127 125"
RNGOPTS2=--setDungeonRng "SMGen 129 123" --setMainRng "SMGen 129 125"

benchMemoryAnim:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --maxFps 100000 --benchmark --benchMessages --stopAfterFrames 33000 --automateAll --keepAutomated --gameMode crawl $(RNGOPTS2) --frontendLazy +RTS -s -A1M -RTS

benchBattle:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 3 --noAnim --maxFps 100000 --frontendNull --benchmark --benchMessages --stopAfterFrames 1500 --automateAll --keepAutomated --gameMode battle $(RNGOPTS1)

benchAnimBattle:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 3 --maxFps 100000 --frontendLazy --benchmark --benchMessages --stopAfterFrames 7000 --automateAll --keepAutomated --gameMode battle $(RNGOPTS1)

benchFrontendBattle:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 3 --noAnim --maxFps 100000 --benchmark --benchMessages --stopAfterFrames 2000 --automateAll --keepAutomated --gameMode battle $(RNGOPTS1)

benchCrawl:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendNull --benchmark --benchMessages --stopAfterFrames 7000 --automateAll --keepAutomated --gameMode crawl $(RNGOPTS)

benchFrontendCrawl:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --benchmark --benchMessages --stopAfterFrames 7000 --automateAll --keepAutomated --gameMode crawl $(RNGOPTS)

benchDig:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendNull --benchmark --benchMessages --stopAfterFrames 1 --automateAll --keepAutomated --gameMode dig $(RNGOPTS)

benchNull: benchBattle benchAnimBattle benchCrawl

bench: benchBattle benchAnimBattle benchFrontendBattle benchCrawl benchFrontendCrawl

# X against BASE, both optional, and ROUNDS for --rounds: tools/bench-sdl.py
bench-sdl:
	python3 tools/bench-sdl.py $(if $(ROUNDS),--rounds $(ROUNDS)) $(if $(BASE),$(BASE) $(or $(X),HEAD),$(X))

# The games of nativeBench, nodeBench and nodeDeployedBench.
BENCHCRAWLOPTS = --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendNull --benchmark --benchMessages --stopAfterFrames 2000 --automateAll --keepAutomated --gameMode crawl $(RNGOPTS)
BENCHBATTLEOPTS = --dbgMsgSer --logPriority 4 --newGame 3 --noAnim --maxFps 100000 --frontendNull --benchmark --benchMessages --stopAfterFrames 1000 --automateAll --keepAutomated --gameMode battle $(RNGOPTS)

nativeBenchCrawl:
	$$(cabal list-bin exe:LambdaHack) $(BENCHCRAWLOPTS)

nativeBenchBattle:
	$$(cabal list-bin exe:LambdaHack) $(BENCHBATTLEOPTS)

nativeBench: nativeBenchBattle nativeBenchCrawl

test: test-short test-medium benchNull

test-gha: test testCrawl-short testCrawl-stopAfterGameOver testDefense-short test-sniff

test-local: test testCrawl-medium testCrawl-stopAfterGameOver testDefense-medium test-sniff

test-short: test-short-new test-short-load testSaveLock

test-medium: testRaid-medium testBrawl-medium testShootout-medium testHunt-medium testFlight-medium testZoo-medium testAmbush-medium testCrawlEmpty-medium testCrawl-medium-know testSafari-medium testSafariSurvival-medium testBattle-medium testBattleDefense-medium testBattleSurvival-medium testDig-medium testDefenseEmpty-medium testMany-teletype

# A second game on the savefile of a running one has to exit, saying why and
# leaving the logs of the running one alone, and a game started once the first
# one ended has to run. A copy of a save has to be saved under the prefix it
# is resumed under, the one whose lock the game holds. A save that fails on a
# full disk has to leave the one before it in place, and the next start to run.
# High scores that fail there have to leave the saves in place, too, in a game
# without --keepAutomated, since only where its end takes the player's faction
# off the AI does an automated game register a score. Last, a second game has to
# be refused also where overrideCmdline of the config file chooses the savefile,
# not the command line. The games run under a HOME of their own, for the sake of
# that config file.
LOCKOPTS=--dumpInitRngs --noAnim --maxFps 100000 --frontendNull --automateAll --keepAutomated
LOCKRAID=--newGame 5 --gameMode raid --stopAfterSeconds
testSaveLock:
	B=$$(cabal list-bin exe:LambdaHack); \
	T=$$(mktemp -d) || exit 1; \
	trap 'rm -rf "$$T"' EXIT; \
	D=$$T/.LambdaHack; \
	play() { HOME="$$T" "$$B" $(LOCKOPTS) --savePrefix "$$@" > /dev/null 2>&1; }; \
	refused() { \
	  play $$1 $(LOCKRAID) 8 & P=$$!; \
	  sleep 3; \
	  ! play $$2 $(LOCKRAID) 1 && \
	  grep -q "already running.*$$3" $$D/stderr.txt && \
	  grep -q setDungeonRng $$D/stdout.txt; S=$$?; \
	  wait $$P && test $$S -eq 0; \
	}; \
	refused lock lock "different --savePrefix" && \
	play lock --newGame 1 --gameMode crawl --stopAfterSeconds 1 && \
	cp $$D/saves/lockLambdaHack.sav $$D/saves/copyLambdaHack.sav && \
	cp $$D/saves/lockLambdaHack.sav $$T/original && \
	play copy --stopAfterSeconds 1 && \
	cmp $$T/original $$D/saves/lockLambdaHack.sav && \
	test -f $$D/saves/copyLambdaHack.sav.old && \
	play "" --newGame 1 --gameMode crawl --stopAfterSeconds 1 && \
	cp $$D/saves/LambdaHack.sav $$T/original && \
	ln -s /dev/full $$D/saves/LambdaHack.sav.tmp && \
	! play "" --stopAfterSeconds 1 && \
	grep -q "No space left" $$D/stderr.txt && \
	test -f $$D/saves/LambdaHack.sav.old && \
	cmp $$T/original $$D/saves/LambdaHack.sav.old && \
	play "" --stopAfterSeconds 1 && \
	ln -s /dev/full $$D/LambdaHack.scores.tmp && \
	! HOME="$$T" timeout 60 "$$B" $(filter-out --keepAutomated,$(LOCKOPTS)) --newGame 1 --gameMode brawl $(RNGOPTS) > /dev/null 2>&1 && \
	grep -q "No space left" $$D/stderr.txt && \
	test -f $$D/saves/LambdaHack.sav && \
	sed -i 's/^overrideCmdline = .*/overrideCmdline = "$(LOCKOPTS) --savePrefix own $(LOCKRAID) 8"/' $$D/config.ui.ini && \
	refused one two overrideCmdline

test-sniff:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 5 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterFrames 1  --dumpInitRngs --automateAll --keepAutomated --gameMode raid --sniff > /tmp/teletypetest.log 2>&1

testMany-teletype:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 9 --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 50 --dumpInitRngs --automateAll --keepAutomated 2> /tmp/teletypetest.log

testMany-sdlInit:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 0 --boostRandomItem --newGame 9 --maxFps 100000 --benchmark --benchMessages --stopAfterSeconds 50 --dumpInitRngs --automateAll --keepAutomated 2> /tmp/teletypetest.log

testRaid-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 20 --dumpInitRngs --automateAll --keepAutomated --gameMode raid 2> /tmp/teletypetest.log

testBrawl-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 20 --dumpInitRngs --automateAll --keepAutomated --gameMode brawl 2> /tmp/teletypetest.log

testShootout-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 20 --dumpInitRngs --automateAll --keepAutomated --gameMode shootout 2> /tmp/teletypetest.log

testHunt-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 20 --dumpInitRngs --automateAll --keepAutomated --gameMode hunt 2> /tmp/teletypetest.log

testFlight-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 3 --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode flight 2> /tmp/teletypetest.log

testZoo-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 2 --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode zoo 2> /tmp/teletypetest.log

testAmbush-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --noAnim --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 20 --dumpInitRngs --automateAll --keepAutomated --gameMode ambush 2> /tmp/teletypetest.log

testCrawl-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 600 --dumpInitRngs --automateAll --keepAutomated --gameMode crawl --assertExplored 5 2> /tmp/teletypetest.log

testCrawl-short:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 60 --dumpInitRngs --automateAll --keepAutomated --gameMode crawl 2> /tmp/teletypetest.log


testCrawl-stopAfterGameOver:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 9 --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 100 --dumpInitRngs --automateAll --keepAutomated --gameMode crawl --stopAfterGameOver 2> /tmp/teletypetest.log

testCrawlEmpty-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode crawlEmpty 2> /tmp/teletypetest.log

testCrawl-medium-know:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix know --newGame 1 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 100 --dumpInitRngs --automateAll --keepAutomated --gameMode crawl --knowItems --exposePlaces --exposeItems --exposeActors --showItemSamples 2> /tmp/teletypetest.log

testSafari-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 100 --dumpInitRngs --automateAll --keepAutomated --gameMode safari 2> /tmp/teletypetest.log

testSafariSurvival-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --noAnim --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode safariSurvival 2> /tmp/teletypetest.log

testBattle-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 3 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 20 --dumpInitRngs --automateAll --keepAutomated --gameMode battle 2> /tmp/teletypetest.log

testBattleDefense-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 7 --noAnim --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode battleDefense 2> /tmp/teletypetest.log

testBattleSurvival-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 7 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode battleSurvival 2> /tmp/teletypetest.log

testDefense-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 9 --noAnim --maxFps 100000 --frontendLazy --benchmark --stopAfterSeconds 600 --dumpInitRngs --automateAll --keepAutomated --gameMode defense 2> /tmp/teletypetest.log

testDefense-short:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 9 --noAnim --maxFps 100000 --frontendLazy --benchmark --stopAfterSeconds 60 --dumpInitRngs --automateAll --keepAutomated --gameMode defense 2> /tmp/teletypetest.log

testDefenseEmpty-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 9 --noAnim --maxFps 100000 --frontendTeletype --benchmark --benchMessages --stopAfterSeconds 40 --dumpInitRngs --automateAll --keepAutomated --gameMode defenseEmpty 2> /tmp/teletypetest.log

testDig-medium:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --newGame 1 --noAnim --maxFps 100000 --frontendTeletype --benchmark --stopAfterFrames 100 --dumpInitRngs --automateAll --keepAutomated --gameMode dig 2> /tmp/teletypetest.log

test-short-new:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix raid --dumpInitRngs --automateAll --keepAutomated --gameMode raid --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix brawl --dumpInitRngs --automateAll --keepAutomated --gameMode brawl --showItemSamples --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix shootout --dumpInitRngs --automateAll --keepAutomated --gameMode shootout --showItemSamples --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix hunt --dumpInitRngs --automateAll --keepAutomated --gameMode hunt --showItemSamples --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix flight --dumpInitRngs --automateAll --keepAutomated --gameMode flight --showItemSamples --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix zoo --dumpInitRngs --automateAll --keepAutomated --gameMode zoo --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix ambush --dumpInitRngs --automateAll --keepAutomated --gameMode ambush --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix crawl --dumpInitRngs --automateAll --keepAutomated --gameMode crawl --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix safari --dumpInitRngs --automateAll --keepAutomated --gameMode safari --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix safariSurvival --dumpInitRngs --automateAll --keepAutomated --gameMode safariSurvival --showItemSamples --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix battle --showItemSamples --dumpInitRngs --automateAll --keepAutomated --gameMode battle --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix battleDefense --dumpInitRngs --automateAll --keepAutomated --gameMode battleDefense --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --newGame 5 --savePrefix battleSurvival --dumpInitRngs --automateAll --keepAutomated --gameMode battleSurvival --frontendTeletype --stopAfterSeconds 2 2> /tmp/teletypetest.log

# $(RNGOPTS) is needed for determinism relative to seed generated before game
# save
test-short-load:
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix raid --dumpInitRngs --automateAll --keepAutomated --gameMode raid --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix brawl --dumpInitRngs --automateAll --keepAutomated --gameMode brawl --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix shootout --dumpInitRngs --automateAll --keepAutomated --gameMode shootout --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix hunt --dumpInitRngs --automateAll --keepAutomated --gameMode hunt --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix flight --dumpInitRngs --automateAll --keepAutomated --gameMode flight --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix zoo --dumpInitRngs --automateAll --keepAutomated --gameMode zoo --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix ambush --dumpInitRngs --automateAll --keepAutomated --gameMode ambush --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix crawl --dumpInitRngs --automateAll --keepAutomated --gameMode crawl --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix safari --dumpInitRngs --automateAll --keepAutomated --gameMode safari --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix safariSurvival --dumpInitRngs --automateAll --keepAutomated --gameMode safariSurvival --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix battle --dumpInitRngs --automateAll --keepAutomated --gameMode battle --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix battleDefense --dumpInitRngs --automateAll --keepAutomated --gameMode battleDefense --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log
	$$(cabal list-bin exe:LambdaHack) --dbgMsgSer --logPriority 4 --boostRandomItem --savePrefix battleSurvival --dumpInitRngs --automateAll --keepAutomated --gameMode battleSurvival --frontendTeletype --stopAfterSeconds 2 $(RNGOPTS) 2> /tmp/teletypetest.log


copy-binary:
	cp $$(cabal list-bin exe:LambdaHack) LambdaHackTheGame

configure-binary-v2:
	cabal configure --disable-tests --disable-library-profiling --disable-profiling --enable-optimization

build-binary-v2:
	cabal build --only-dependencies . --enable-optimization
	cabal build exe:LambdaHack --enable-optimization

copy-directory:
	mkdir -p LambdaHackTheGame/GameDefinition
	cp GameDefinition/InGameHelp.txt LambdaHackTheGame/GameDefinition
	cp GameDefinition/PLAYING.md LambdaHackTheGame/GameDefinition
	cp README.md LambdaHackTheGame
	cp CHANGELOG.md LambdaHackTheGame
	cp LICENSE LambdaHackTheGame
	cp COPYLEFT LambdaHackTheGame
	cp CREDITS LambdaHackTheGame

build-binary-windows: configure-binary-v2 build-binary-v2 copy-directory

build-directory: configure-binary-v2 build-binary-v2 copy-directory copy-binary

build-binary-ubuntu: build-directory
	LambdaHackTheGame/LambdaHack --version > /dev/null; \
	LH_VERSION=$$(cat ~/.LambdaHack/stdout.txt); \
	tar -czf LambdaHack_$${LH_VERSION}_ubuntu-16.04-amd64.tar.gz LambdaHackTheGame

build-binary-macosx: build-directory
	LambdaHackTheGame/LambdaHack --version > /dev/null; \
	LH_VERSION=$$(cat ~/.LambdaHack/stdout.txt); \
	OS_VERSION=$$(sw_vers -productVersion); \
	tar -czf LambdaHack_$${LH_VERSION}_macosx-$${OS_VERSION}-amd64.tar.gz LambdaHackTheGame

build-wasm:
	. ~/.ghc-wasm/env; \
	wasm32-wasi-cabal build exe:LambdaHack --enable-optimization

POSTLINK = ~/.ghc-wasm/wasm32-wasi-ghc/lib/post-link.mjs

# The reactor the page ships, built by the toolchain
# tools/build-wasm-tailcall.sh builds, ghc-wasm-meta's stock one with
# WebAssembly's tail calls, into a build directory of its own, its GHC reporting
# the stock one's version. Its cabal needs --no-semaphore, as the script says.
# Where the script stopped halfway, the stock GHC may be there in its place,
# hence the look for the flag.
# build-ts and page-gate use it, CI and the other targets the stock toolchain.
TAILCALL ?= $(HOME)/slop/ghc-wasm-tailcall
TAILCALL_ENV = { grep -qs -- -mtail-call $(TAILCALL)/wasm32-wasi-ghc/lib/settings || \
	{ echo "no toolchain with tail calls at $(TAILCALL): tools/build-wasm-tailcall.sh builds it"; \
	  exit 2; }; } && \
	. $(TAILCALL)/env
TAILCALL_CABAL = wasm32-wasi-cabal --builddir=dist-newstyle/tailcall
# The expensive assertions, which a development checkout's cabal.project.local
# turns on, are off: some fail in a dungeon a player's game can go on in.
build-wasm-tailcall:
	$(TAILCALL_ENV) && \
	$(TAILCALL_CABAL) build exe:LambdaHack --enable-optimization --no-semaphore \
	  --flags=-with_expensive_assertions

# ts-src's packages, installed whenever the lock or the manifest is newer than
# the last install, for every target that runs ts-src's tools or loads lz-string
# from them. npm ci needs the registry, so only a run that installs needs the
# network.
NPM_CI = ts-src/node_modules/.npm-ci
$(NPM_CI): ts-src/package-lock.json ts-src/package.json
	cd ts-src && npm ci && touch node_modules/.npm-ci

# Chained with && so the log ends at the command that failed; otherwise a build
# failure runs on into post-link and the test driver, and their complaints about
# the missing binary bury the real error. The trap both removes the temporary
# directory and lets the last command's status stand. The stub content's cases
# and the sample game's are two executables, test and test-game, run in turn,
# the first to fail ending the recipe. $(NPM_CI) installs lz-string, which
# the driver's LZString stub loads. Each wasm list-bin repeats its build's
# --enable-optimization: the path it names follows that setting, and under the
# development config's `optimization: False` a bare list-bin names a noopt/
# build instead.
test-wasm: $(NPM_CI)
	. ~/.ghc-wasm/env; \
	T=$$(mktemp -d); \
	trap 'rm -rf "$$T"' EXIT; \
	wasm32-wasi-cabal build test test-game --enable-optimization && \
	for c in test test-game; do \
	  W=$$(wasm32-wasi-cabal list-bin $$c --enable-optimization) && \
	  $(POSTLINK) --input "$$W" --output "$$T/ghc_wasm_jsffi.mjs" && \
	  node ts-src/run-wasm-test.mjs "$$W" "$$T/ghc_wasm_jsffi.mjs" || exit 1; \
	done

# Every mode of ts-src/run-wasm-game.mjs under Node: a self-played game run to
# its end under --frontendNull, then the reactor's exports, called as the page
# calls them, once plain and once under --printEachScreen, the two side by side,
# the plain run's lines printed after the other's. CI's test-wasm job runs it.
test-reactor: build-wasm $(NPM_CI)
	$(nodeBuilt) --newGame 1 --gameMode crawl --noAnim --maxFps 100000 --frontendNull --benchmark --stopAfterFrames 200 --automateAll --keepAutomated || exit 1; \
	node ts-src/run-wasm-game.mjs "$$W" "$$T/ghc_wasm_jsffi.mjs" > "$$T/plain.log" 2>&1 & P=$$!; \
	node ts-src/run-wasm-game.mjs "$$W" "$$T/ghc_wasm_jsffi.mjs" --printEachScreen; S=$$?; \
	wait $$P; Q=$$?; \
	cat "$$T/plain.log"; \
	test $$S -eq 0 -a $$Q -eq 0

# deployPage puts the page into the directory given: its own files, the bundle,
# the glue and the binary, build-wasm-tailcall's, under $(TAILCALL_ENV), the
# scripts and the binary then given names with a hash of their contents.
# build-ts deploys it and page-gate gates it, so the gate loads the files
# build-ts deploys.
PAGE_FILES = GameDefinition/index.html GameDefinition/fonts/16x16xw.woff GameDefinition/fonts/*.ttf.woff
LZSTRING = ts-src/node_modules/lz-string/libs/lz-string.min.js
deployPage = cp $(PAGE_FILES) "$(1)" && \
	(cd ts-src && BUILD_OUTDIR="$(1)" npm run build) && \
	cp $(LZSTRING) "$(1)" && \
	W=$$($(TAILCALL_CABAL) list-bin exe:LambdaHack --enable-optimization) && \
	$(TAILCALL)/wasm32-wasi-ghc/lib/post-link.mjs --input "$$W" \
	  --output "$(1)/ghc_wasm_jsffi.mjs" && \
	cp "$$W" "$(1)/LambdaHack.wasm" && \
	node ts-src/hash-names.mjs "$(1)"

build-ts: build-wasm-tailcall $(NPM_CI)
	$(TAILCALL_ENV) && \
	$(call deployPage,$(CURDIR)/../lambdahack.github.io)

# nativeBench's games on the wasm reactor under ts-src/run-wasm-game.mjs and
# ~/.ghc-wasm/env's node: nodeBench, like test-reactor, on the build tree's
# reactor, and nodeDeployedBench on the reactor and glue build-ts deployed. The
# driver bounds no game under --frontendNull, so timeout bounds each, and a hang
# fails the target as a crash does. The report is on stdout, which only the
# native executable redirects.
NODEBENCHTIMEOUT=600
nodeGame = timeout $(NODEBENCHTIMEOUT) node ts-src/run-wasm-game.mjs
nodeBuilt = . ~/.ghc-wasm/env && \
	T=$$(mktemp -d) && \
	trap 'rm -rf "$$T"' EXIT && \
	W=$$(wasm32-wasi-cabal list-bin exe:LambdaHack --enable-optimization) && \
	$(POSTLINK) --input "$$W" --output "$$T/ghc_wasm_jsffi.mjs" && \
	$(nodeGame) "$$W" "$$T/ghc_wasm_jsffi.mjs"

nodeBenchCrawl: build-wasm $(NPM_CI)
	$(nodeBuilt) $(BENCHCRAWLOPTS)

nodeBenchBattle: build-wasm $(NPM_CI)
	$(nodeBuilt) $(BENCHBATTLEOPTS)

nodeBench: nodeBenchBattle nodeBenchCrawl

nodeDeployedBench: $(NPM_CI)
	. ~/.ghc-wasm/env && \
	$(nodeGame) ../lambdahack.github.io/LambdaHack*.wasm ../lambdahack.github.io/ghc_wasm_jsffi*.mjs $(BENCHBATTLEOPTS) && \
	$(nodeGame) ../lambdahack.github.io/LambdaHack*.wasm ../lambdahack.github.io/ghc_wasm_jsffi*.mjs $(BENCHCRAWLOPTS)

test-ts: $(NPM_CI)
	cd ts-src && \
	npm run typecheck && npm run format:check && npm test

# The deployed-page gate: the page as build-ts would deploy it, in a scratch
# directory, loaded in headless Firefox and headless Chromium and required to do
# in each what the header of ts-src/page-gate.mjs lists. Local only, by ruling;
# run before every browser landing.
page-gate: build-wasm-tailcall $(NPM_CI)
	$(TAILCALL_ENV) && \
	T=$$(mktemp -d) && \
	trap 'rm -rf "$$T"' EXIT && \
	$(call deployPage,$$T) && \
	node ts-src/page-gate.mjs "$$T"

# The doctests, one run per library, a component's doctests being its own,
# with doctest installed first by `cabal install doctest --ignore-project
# --overwrite-policy=always`. --with-repl, not --with-compiler, which would
# hand cabal doctest as the compiler and have it try to build the `definition`
# dependency with it. The properties among the examples need QuickCheck, on
# which lib:LambdaHack depends already, and template-haskell, given to GHC and
# not by --build-depends, for which cabal would configure the libraries anew
# and GHC compile them again, now and in the next build. doctest exits 0 having
# found no example, so its count is read too: every run must print one, and
# lib:LambdaHack's, the library holding the examples, must not be 0.
DOCTEST_LIBS ?= definition lib:LambdaHack this-game-content this-game-src
doctest:
	cabal build && \
	T=$$(mktemp) && \
	trap 'rm -f "$$T"' EXIT && \
	for c in $(DOCTEST_LIBS); do \
	  cabal repl --with-repl=doctest \
	    --repl-options='-w -Wdefault -package template-haskell' "$$c" \
	    > "$$T" 2>&1 || { cat "$$T"; exit 1; }; \
	  cat "$$T"; \
	  n=$$(sed -n 's/.*Examples: \([0-9]*\) .*/\1/p' "$$T" | tail -n 1); \
	  [ -n "$$n" ] || { echo "$$c: doctest printed no example count"; exit 1; }; \
	  echo "$$c: $$n examples"; \
	  if [ "$$c" = lib:LambdaHack ] && [ "$$n" -eq 0 ]; then \
	    echo "$$c: no example found"; exit 1; \
	  fi; \
	done

serve-wasm:
	cd ../lambdahack.github.io && \
	node serve.mjs . 8080

BROWSER ?= firefox

run-wasm:
	$(BROWSER) http://localhost:8080/

# The frontend smokes: a few frames of benchFrontendBattle through the event
# loop of a shipped frontend other than teletype, whose loop the playtests
# enter, and on the reactor, on the null frontend. Exit status alone cannot
# tell a game that ran from one that quit at frame zero, so each smoke also
# requires the frame count of the benchmark report to reach --stopAfterFrames,
# read where stdout went: GameDefinition/Main.hs redirects it, natively, to
# ~/.LambdaHack/stdout.txt unless it is a terminal.
SMOKEFRAMES=60
SMOKEOPTS=--dbgMsgSer --logPriority 4 --newGame 3 --noAnim --maxFps 100000 --benchmark --benchMessages --stopAfterFrames $(SMOKEFRAMES) --automateAll --keepAutomated --gameMode battle $(RNGOPTS1)
smokeFrames=N=$$(sed -n 's/.*Session time: .*; frames: \([0-9]*\)\..*/\1/p' $(1)) && echo "frames: $$N" && test "$$N" -ge $(SMOKEFRAMES)

# Under script the pty is a terminal, so the report is in its capture.
smokeANSI:
	script -e -q -c '$$(cabal list-bin exe:LambdaHack) $(SMOKEOPTS) --frontendANSI' /tmp/smokeANSI.log < /dev/null > /dev/null
	$(call smokeFrames,/tmp/smokeANSI.log)

# Under xvfb-run stdout is not a terminal, and > /dev/null keeps it so when make
# runs in one, so the report is in ~/.LambdaHack/stdout.txt, deleted first lest
# an earlier game's report pass for this one's. Xvfb needs /tmp/.X11-unix, which
# the dev machine's /tmp lacks, and segfaults there in GLX init through NVIDIA's
# EGL unless EGL is pinned to Mesa. The game plays windowed on xvfb-run's
# default screen, then in fullscreen on a screen wider than the windowed
# picture, on one narrower and on one where a cell rounded to the nearest size
# is too wide, and Sdl.hs's startup asserts that the picture fits its output and
# fills it. The assertion's message is in ~/.LambdaHack/stderr.txt, shown where
# a run fails and deleted first for the same reason.
MESAEGL=/usr/share/glvnd/egl_vendor.d/50_mesa.json
smokeSdlRun=rm -f ~/.LambdaHack/stdout.txt ~/.LambdaHack/stderr.txt && $(if $(wildcard $(MESAEGL)),__EGL_VENDOR_LIBRARY_FILENAMES=$(MESAEGL)) LIBGL_ALWAYS_SOFTWARE=1 xvfb-run -a $(1) $$(cabal list-bin exe:LambdaHack) $(SMOKEOPTS) $(2) > /dev/null || { cat ~/.LambdaHack/stderr.txt; exit 1; }
smokeSdl:
	mkdir -p /tmp/.X11-unix
	$(call smokeSdlRun,,)
	$(call smokeFrames,~/.LambdaHack/stdout.txt)
	$(call smokeSdlRun,-s "-screen 0 1920x1080x24",--fullscreenMode BigBorderlessWindow)
	$(call smokeFrames,~/.LambdaHack/stdout.txt)
	$(call smokeSdlRun,-s "-screen 0 1024x768x24",--fullscreenMode BigBorderlessWindow)
	$(call smokeFrames,~/.LambdaHack/stdout.txt)
	$(call smokeSdlRun,-s "-screen 0 2048x1152x24",--fullscreenMode BigBorderlessWindow)
	$(call smokeFrames,~/.LambdaHack/stdout.txt)

# The game keeps its picture in textures it draws into, which SDL's default
# renderer on Windows empties at times, saying so in an event. Imitated
# by tools/lost-picture.c, preloaded: the last picture has to be that of a game
# which lost nothing, also where the loss comes at the end of a redraw,
# the third picture shown after the window is exposed; and a game that loses
# each picture has to go on. A fullscreen game whose window is moved to another
# monitor, imitated there too, has to end with the picture of a game played
# on a monitor of that size. Xvfb has no window manager to make the window
# as large as SDL takes it to be, and OpenGL reads no pixel past its edge,
# so these two games are drawn by the software renderer.
LOSTGAME=timeout 60 xvfb-run -a -s "-screen 0 $$SCREEN" env HOME="$$T" LD_PRELOAD="$$T/lost-picture.so"
testLostPicture:
	mkdir -p /tmp/.X11-unix
	B=$$(cabal list-bin exe:LambdaHack); \
	T=$$(mktemp -d) || exit 1; \
	trap 'rm -rf "$$T"' EXIT; \
	$(CC) -Wall -Wextra -Werror -shared -fPIC -o "$$T/lost-picture.so" \
	  tools/lost-picture.c $$(pkg-config --cflags sdl2) -ldl || exit 1; \
	play() { \
	  P=$$1; shift; \
	  $(if $(wildcard $(MESAEGL)),__EGL_VENDOR_LIBRARY_FILENAMES=$(MESAEGL)) LIBGL_ALWAYS_SOFTWARE=1 \
	  $(LOSTGAME) PICTURE="$$T/$$P" "$$@" "$$B" $(SMOKEOPTS) --fullscreenMode $$MODE > /dev/null \
	  || { echo "$$P: the game failed"; cat "$$T/.LambdaHack/stderr.txt"; return 1; }; \
	}; \
	same() { cmp "$$T/$$KEPT" "$$T/$$1" || { echo "$$1: another picture"; return 1; }; }; \
	SCREEN=1280x1024x24 MODE=NotFullscreen KEPT=kept; \
	play kept && \
	play lost LOSE=30 && same lost && \
	play lost-in-redraw EXPOSE=30 LOSE=33 && same lost-in-redraw && \
	play lost-each-time LOSE=0 && \
	SCREEN=1024x768x24 MODE=BigBorderlessWindow KEPT=small && \
	play small SDL_RENDER_DRIVER=software && \
	SCREEN=1920x1080x24 && \
	play moved SDL_RENDER_DRIVER=software MOVE=30 && same moved

# The reactor's smoke plays the same frames under Node on the null frontend, so
# it checks the reactor's build, its exports and a game to its end, and no event
# loop of Wasm.hs. The report is on the driver's stdout, captured here.
smokeNodeBench: build-wasm $(NPM_CI)
	$(nodeBuilt) $(SMOKEOPTS) --frontendNull > /tmp/smokeNodeBench.log
	$(call smokeFrames,/tmp/smokeNodeBench.log)
