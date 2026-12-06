## Training cards: the Gulf of Thailand teaching system

> **For training, not for advice.** The teaching system makes the
> principles of mixed-fishery management visible with few moving parts.
> Stock data come from mmsyapp; prices, costs, fleet numbers and gear
> overlaps are indicative. It is not a stock assessment and must not be
> used to set effort or catch limits.

**Start.** Tab *1. Set-up*, System: **Gulf of Thailand training**.

The system has six stocks, each there to teach one principle:

| Stock | Teaches |
|---|---|
| Shrimps (fast, valuable; trawl and small-scale) | the profit driver |
| Indo-Pacific mackerel (purse seine) | a single-fleet target; seasonal closure |
| Anchovies (light-luring purse seine) | optimising for one stock |
| Squids (fast; all three fleets) | a shared resource |
| Threadfin breams (demersal; trawl) | ordinary trawl by-catch |
| Sharks (slow; by-catch of trawl and small-scale) | the choke stock |

Three fleets, counted in vessels, fish from three landing sites:

| Landing site | Vessels | Range |
|---|---|---|
| Harbour (centre) | 240 trawlers, 80 purse seiners | trawl 60 km, purse seine 150 km |
| Beach (south) | 1800 small-scale boats | 15 km: the south coast |
| Jetty (north) | 1200 small-scale boats, 60 trawlers | 15 km: the north coast |

Six metiers: small-scale on the south and the north coast; trawl on the
inner shelf (25 km offshore) and the outer shelf (70 km); purse seine for
mackerel and for anchovy. A far ground costs fishing time: trawlers spend
three quarters of a day travelling to the outer shelf.

The status quo is open access: every vessel that covers its costs goes
fishing, and today that is every registered vessel (overcapacity). The
*Segments* table shows days, active vessels and trips; the *Landing sites*
table shows them by site, as a frame survey would count them.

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

**Look for.** Closed days do not disappear: about 20,000 trawl days move to
the outer shelf, where the sharks are. But the outer shelf is at the edge
of the trawlers' range, so most of those days are spent travelling: the
fishing they do falls, and sharks and threadfin breams recover.

**Discuss.** Would the closure still help if trawlers could reach the outer
shelf easily (card 5)? When does a closure only move the problem?

### Card 5: landing sites and fishing range

**Question.** Who can reach which grounds, and what if that changes?

**Do.** Tab *1*: read the *Landing sites* table (vessels and trips by site).
Then raise the **trawl range** from 60 to 120 km (bigger engines, more
fuel) and compare the status quo. Try also the small-scale range, 15 to 80
km.

**Look for.** With a 120 km range, trawlers fish the outer shelf about five
times more: sharks fall from about 0.46 to 0.25 Bmsy and threadfin breams
from 0.15 to 0.06. With an 80 km range, small-scale boats spread between
the two coasts; the stocks change little. Range, not only the number of
vessels, decides where the fishing goes.

**Discuss.** How would you find out each fleet's range (logbooks, VMS,
interviews at the landing sites)? Is a limit on engine power a management
measure?

### Card 6: what the rule can see

**Question.** What if only some stocks are assessed?

**Do.** Tab *5*: tick "HCR, weakest link" and "HCR, indicator species"
(fleet status: weakest link); run.

**Look for.** With indicator species only, the rule cannot see the sharks:
it cuts less, and the sharks decline unnoticed.

**Discuss.** Which stocks would you monitor first? Management simulation
rests on the data and assessments that come first.
