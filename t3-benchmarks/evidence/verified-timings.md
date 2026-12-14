# Independent recalculation of Oxc timings

All times are in ms. Positive changes mean faster. The last column counts lower trial times.

| Comparison | Control median | Trial median | Change between medians | Median paired reduction | Wins |
| --- | ---: | ---: | ---: | ---: | ---: |
| Main vs npm, raw | 2,790.65 | 1,661.82 | 40.45% | 42.06% | 8/8 |
| Main vs npm, default | 11,271.97 | 11,439.11 | -1.48% | -1.07% | 2/5 |
| Token preallocation vs upstream | 2,371.59 | 2,216.54 | 6.54% | 5.20% | 14/16 |
| Preallocation with traversal | 2,860.39 | 2,704.49 | 5.45% | -3.11% | 3/8 |
| Member decode CPU | 746.64 | 709.24 | 5.01% | 3.87% | 22/32 |
| Member warm elapsed | 1,496.42 | 1,452.31 | 2.95% | 1.62% | 21/32 |
| Member original raw flag | 1,942.80 | 1,881.70 | 3.14% | 7.22% | 17/24 |
| Member current raw flag | 2,180.20 | 2,200.05 | -0.91% | -1.10% | 8/16 |
| Stack compact vs main | 1,276.58 | 844.75 | 33.83% | 32.75% | 12/12 |
| Stack ranges vs parent | 1,207.87 | 918.68 | 23.94% | 21.82% | 11/12 |
| Stack native vs main | 2,016.71 | 1,797.16 | 10.89% | 9.64% | 10/12 |
| Stack default JS | 14,598.42 | 13,850.74 | 5.12% | 1.42% | 4/8 |
| Async queue, 32,768 declarations | 1,586.68 | 684.54 | 56.86% | 51.12% | 15/16 |
| Indentation, Rust only | 478.13 | 485.16 | -1.47% | 1.85% | 18/32 |
| Indentation, native elapsed | 633.49 | 599.37 | 5.39% | 2.09% | 22/32 |
| Indentation, fresh raw | 1,871.55 | 1,782.34 | 4.77% | 7.13% | 16/20 |
| Final raw head vs npm | 4,264.18 | 2,524.95 | 40.79% | 41.68% | 20/20 |
| Final raw member vs npm | 4,264.18 | 2,575.06 | 39.61% | 37.31% | 20/20 |
| Final raw member vs head | 2,524.95 | 2,575.06 | -1.98% | -4.99% | 8/20 |
| Final raw indentwords vs head | 2,524.95 | 2,532.33 | -0.29% | 5.42% | 11/20 |
| Final raw indentwords vs member | 2,575.06 | 2,532.33 | 1.66% | 3.44% | 11/20 |
| Final raw memberindent vs head | 2,524.95 | 2,552.25 | -1.08% | 5.76% | 11/20 |
| Final raw memberindent vs member | 2,575.06 | 2,552.25 | 0.89% | 0.44% | 10/20 |
| Final raw memberindent vs indentwords | 2,532.33 | 2,552.25 | -0.79% | 2.52% | 11/20 |
| Indentation all raw rounds | 2,222.78 | 2,085.37 | 6.18% | 6.30% | 27/40 |
| finalcount tokenarray vs tokenmain | 3,139.60 | 2,991.72 | 4.71% | 11.27% | 6/8 |
| finalcount tokenmemberonly vs tokenmain | 3,139.60 | 3,228.04 | -2.82% | 6.51% | 6/8 |
| finalcount tokenmembers vs tokenmain | 3,139.60 | 2,797.96 | 10.88% | 14.37% | 7/8 |
| finalcount tokenmembers vs tokenarray | 2,991.72 | 2,797.96 | 6.48% | 7.72% | 5/8 |
| finalcount tokenmembers vs tokenmemberonly | 3,228.04 | 2,797.96 | 13.32% | 11.11% | 6/8 |
| finalwalk tokenarray vs tokenmain | 3,015.11 | 3,029.92 | -0.49% | 0.98% | 4/8 |
| finalwalk tokenmemberonly vs tokenmain | 3,015.11 | 2,980.60 | 1.14% | 5.25% | 5/8 |
| finalwalk tokenmembers vs tokenmain | 3,015.11 | 3,135.72 | -4.00% | -0.36% | 4/8 |
| finalwalk tokenmembers vs tokenarray | 3,029.92 | 3,135.72 | -3.49% | 2.40% | 5/8 |
| finalwalk tokenmembers vs tokenmemberonly | 2,980.60 | 3,135.72 | -5.20% | -3.11% | 1/8 |
| Count, all rounds | 2,397.94 | 2,282.29 | 4.82% | 5.70% | 24/30 |
| Walk, all rounds | 2,950.87 | 2,727.91 | 7.56% | -1.42% | 7/16 |
| Member original flag, all rounds | 2,144.78 | 2,082.65 | 2.90% | 2.46% | 29/52 |
| Combined tokens repeat | 3,436.83 | 2,989.29 | 13.02% | 9.92% | 5/8 |
| Combined tokens across rounds | 3,250.47 | 2,903.74 | 10.67% | 12.53% | 12/16 |
