# the stand-in tests: TEST passes if code.c has TEST.t's text in it (and
# TEST.err says which threads it ran on)
clean:
	@true

%.test:
	@if grep -qF "$$(cat $*.t)" code.c; then echo pass; else echo fail; fi > $*.result
	@grep -cF "$$(cat $*.t)" code.c > $*.out || true
	@echo built > build/$*.built
	@grep Cpus_allowed_list /proc/self/status | cut -f2 > $*.err
