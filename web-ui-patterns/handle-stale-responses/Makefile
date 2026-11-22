# `make dev` starts everything (foreman reads the Procfile), then open
# http://127.0.0.1:4400/ for the list of pages.
.PHONY: install dev typecheck reset random fixed none scenario-1 scenario-2 scenario-2-inbound

install:
	cd server && npm install
	cd elm && npm install
	cd angular && npm install
	cd react && npm install
	cd relay && npm install

dev:
	foreman start

typecheck:
	cd server && npm run -s typecheck
	cd angular && npm run -s typecheck
	cd react && npm run -s typecheck
	cd relay && npx relay-compiler && npm run -s typecheck

# Server state and latency, changed while it runs.
LATENCY = curl -s -XPOST localhost:4400/_latency -d

reset:
	curl -s -XPOST localhost:4400/_reset; echo

random:
	$(LATENCY) '{"mode":"random"}'; echo

fixed:
	$(LATENCY) '{"mode":"fixed","fixedMs":400}'; echo

none:
	$(LATENCY) '{"mode":"none"}'; echo

# Type "abc": the answer for "ab" lands 1 s late, after the one for "abc".
scenario-1:
	$(LATENCY) '{"mode":"two-chars","slowMs":1000,"slowLeg":"outbound"}'; echo

# Type "ab", then create a user within 10 s: the late "ab" answer lands after.
scenario-2:
	$(LATENCY) '{"mode":"two-chars","slowMs":10000,"slowLeg":"outbound"}'; echo

# The same, slowed on the way in: the search reads the store after the write.
scenario-2-inbound:
	$(LATENCY) '{"mode":"two-chars","slowMs":10000,"slowLeg":"inbound"}'; echo
