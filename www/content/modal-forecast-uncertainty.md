**How quickly can trends change?** controls how much INFLAenza lets the short-term trend move away from the usual seasonal pattern.

- **Flexible (default):** follows recent ups and downs closely. Forecast ranges are wider.
- **Moderate:** smoother; forecasts return to the usual seasonal pattern sooner, with narrower ranges.
- **Steady:** smoothest; forecasts stay close to the usual seasonal pattern, with the narrowest ranges.

If INFLAenza's ranges look too wide in **Compare past performance** (95% coverage well above 0.95), try Moderate. If they are too narrow (coverage well below 0.95), keep Flexible.

*Technical detail: this sets the penalized-complexity prior on the precision of the AR(1) short-term effect (standard deviation 1, 0.2 or 0.05 with 1% tail probability).*
