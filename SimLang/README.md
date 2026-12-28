# SimLang — private development candidate 0.0.0.9000

Native SimLang is authoritative; R is the reference host. S0F-F final private baseline candidate. Original software MIT licensed; see installed Unicode notices for derived data. R 4.5.2 is the tested minimum, not a claim about earlier versions. Native final check pending. No public release authorized.

```r
library(SimLang)
source <- sl_read(system.file("examples", "normal-baseline.sim", package="SimLang"))
ast <- sl_parse_source(source)
ir <- sl_compile(source, "I5D-normal-fixture", "r1")
```

The inherited scoped execution exports use a character source string (e.g. `rawToChar(source)`), not raw bytes. Restricted workflow passed S0F-E on the previous metadata candidate; evidence inheritance is scoped. No alternate R scientific declaration grammar.
