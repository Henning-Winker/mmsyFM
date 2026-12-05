## Training cards: the Gulf of Thailand teaching system

> **For training, not for advice.** The teaching system makes the
> principles of mixed-fishery management visible with few moving parts.
> Stock data come from mmsyapp; prices, costs, fleet numbers and gear
> overlaps are indicative. It is not a stock assessment and must not be
> used to set effort or catch limits.

**Start.** Tab *1. Set-up*, System: **Gulf of Thailand training**. Leave
"Landing sites and fishing range" unticked until card 5.

The system has six stocks, each there to teach one principle:

| Stock | Teaches |
|---|---|
| Shrimps (fast, valuable; trawl and small-scale) | the profit driver |
| Indo-Pacific mackerel (purse seine) | a single-fleet target; seasonal closure |
| Anchovies (light-luring purse seine) | optimising for one stock |
| Squids (fast; all three fleets) | a shared resource |
| Threadfin breams (demersal; trawl) | ordinary trawl by-catch |
| Sharks (slow; by-catch of trawl and small-scale) | the choke stock |

Three fleets, counted in vessels: 300 trawlers (up to 200 days a year, 3
days per trip), 80 purse seiners (180 days) and 3000 small-scale boats (150
days). The status quo is open access: every vessel that covers its costs
goes fishing. The *Segments* table shows the days, the active vessels and
the trips.

---

### Card 1: from one shared fleet to many fleets

**Question.** What changes when fishers choose where to fish?

**Do.** Tab *3. Yield curves*: show "Shared q" (the mseSEA model: one
effort pool, fixed catchability) and "Profit-seeking fleets".

**Look for.** The shared fleet gives the textbook dome. Profit-seeking
fleets move effort away from depleted stocks, and the curve flattens.

**Discuss.** Which is closer to the fishery you know? Why do the sharks
decline under both?

### Card 2: who catches what, and the choke stock

**Question.** How much fishing keeps every stock safe?

**Do.** Tab *1*: in the catchability plot, who catches the sharks? Tab *4.
Safeguarded MMSY*: maximise total yield with caps by segment.

**Look for.** Which stock ends lowest, and is it held at Bpa (0.5 Bmsy)?
The table shows the caps as active vessels by fleet: which fleets are cut
most?

**Discuss.** The single-stock MSYs do not add up. Who gives up fishing to
protect the weakest stock, and is that fair?

### Card 3: fixed effort or a harvest control rule

**Question.** Why revise effort every year?

**Do.** Tab *5. Harvest strategy*: tick "Fixed MMSY effort", "HCR,
value-weighted" and "HCR, weakest link"; run; open the boxplots and the
decision table.

**Look for.** Fixed effort works at equilibrium, but not after bad years or
assessment errors. The rule cuts effort below the trigger (Bpa), at most
20% a year, never below 10%. The weakest link protects the sharks but keeps
fleets low for a long time.

**Discuss.** What does "full effort" mean, and who sets the trigger?

### Card 4: closures and displacement

**Question.** Where does the effort go when a ground is closed?

**Do.** Tab *5*: under metier closures, close `TR_inner` from February to
May; tick "No control" and "Metier closures only"; run, and compare the
fleet and stock projections.

**Look for.** Closed days do not disappear: trawlers move to the outer
shelf, where the sharks are.

**Discuss.** When does a closure help the choke stock, and when does it
only move the problem?

### Card 5: landing sites and fishing range

**Question.** Can every vessel reach every ground?

**Do.** Tab *1*: tick "Landing sites and fishing range". The status quo
now shows a frame survey: vessels, active vessels and trips by landing site
(Harbour, Beach, Jetty).

**Look for.** Small-scale boats reach only the coastal ground (15 km).
Trawlers (50 km) spend much of a day travelling to the outer shelf, so they
fish the inner shelf more and the outer shelf less: the sharks and
threadfin breams on the outer shelf recover. These are the quantities a
frame survey counts (see the casimir catch survey trainer).

**Discuss.** How would you find each fleet's range? What would a closure
near a beach site do to its small-scale boats?

### Card 6: what the rule can see

**Question.** What if only some stocks are assessed?

**Do.** Tab *5*: tick "HCR, weakest link" and "HCR, indicator species"
(fleet status: weakest link); run.

**Look for.** With indicator species only, the rule cannot see the sharks:
it cuts less, and the sharks decline unnoticed.

**Discuss.** Which stocks would you monitor first? Management simulation
rests on the data and assessments that come first.
