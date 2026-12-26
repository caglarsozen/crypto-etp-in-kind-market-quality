# Market Quality Around the In-Kind Transition in U.S. Spot Crypto Exchange-Traded Products

Online Resource 1 accompanies the article. It preserves the R analysis through 18 September 2026 and adds the six-fund net asset value (NAV) checks in [nav_check](nav_check/). All reported NAV quantities use basis points. The six-fund NAV panel, eight-fund spread panel and 19-versus-six regulatory comparison have distinct samples.

## Verify the published results

From the root of the downloaded repository, use Python with NumPy, pandas and SciPy. The tested versions are recorded in [requirements.txt](nav_check/requirements.txt).

~~~sh
python -m pip install -r nav_check/requirements.txt
python nav_check/check_nav.py
~~~

The default command works offline with the included summary inputs. It calculates the 24 asset, outcome and baseline combinations, fixed-effects coefficients, clustered uncertainty and two-sided Webb probabilities. It also checks the archived event series and original full-panel estimates. This verifies arithmetic conditional on the supplied aggregates. Individual fund-day observations and provider downloads require the next workflow.

- [Table 1 contrasts and group levels](nav_check/contrasts.csv) and [fund means](nav_check/fund_means.csv)
- [Table 2 NAV estimates](nav_check/estimates.csv), [aggregate inputs](nav_check/model_inputs.csv) and [daily variation](nav_check/post_variation.csv)
- [Definitions, calculations and limits](nav_check/README.md) and [issuer evidence](nav_check/sources.csv)
- [Daily group gaps for Figure 3](tables/nav_july_event_days.csv) and [figure code](presentation/rebuild_manuscript_figures.py)

The early and comparison group levels for each window are averages. The event file gives daily differences between groups. The 40-session reference ending 28 July starts on 30 May, two trading dates before the displayed event series. Its complete window is available in the fund means. The default check uses these means and separately compares all pre-period gaps covered by the displayed dates with the event file.

## Re-estimate the NAV results

Supply the frozen panel from the original run, using the actual local path in place of the example.

~~~sh
python nav_check/check_nav.py --panel /path/to/csv/nav_analysis_panel.csv
~~~

This command recomputes the daily outcomes, estimation samples and all aggregate inputs before comparing them with the archived files. It also accepts the corresponding nav/nav_daily.csv. The printed hash match applies specifically to the original joined CSV. The same data with different formatting can produce a different hash. Add the optional argument --write followed by a new directory to export aggregate calculations for comparison. The exact-comparison mode omits --write.

The original joined CSV contains 2,574 rows. Its SHA-256 fingerprint is 23a84431e5481057cfe0c7c56c23e62822b6fda84d8c084a05515b31d56616a2. Only symbol (or ticker), date and signed_premium_bps are required. The complete issuer series and joined panel embed provider observations. We could not establish permission to redistribute these series. The archive provides source URLs, construction code, summary inputs and checksums. No individual provider prices or daily issuer premiums are needed for aggregate verification.

## Rebuild from source histories

The legacy [R launcher](analysis/BASLAT_TAM_ANALIZ.R) and three R modules implement the broader analysis. Source the launcher in R from an extracted copy or use Rscript. The launcher searches for a previous Yahoo snapshot and can access provider websites when local inputs are missing. CRYPTO_ETP_DATA_ROOT points to the data directory. The NAV construction module is [02_NAV_Analizi.R](analysis/02_NAV_Analizi.R). [Issuer source register](tables/nav_sources.csv) lists expected dates and units. The 2025 VanEck URL uses a relative calendar year. A later request may return a different year. The original HTML hashes were unavailable for this export.

Exact reconstruction from raw histories requires the original issuer snapshots, frozen Yahoo data and corresponding corporate-action inputs. A new download may change the sample or fail a coverage check. Compare fingerprints with the [original run manifest](provenance/original_run_output_manifest.csv) before treating inputs as identical. The [package versions](tables/package_versions.csv) describe direct R dependencies. The original Windows lockfile is listed in the run manifest but unavailable in this archive.

The [archive manifest](archive_sha256.csv) covers the distributed files other than itself. The [export register](provenance/export_scope.csv) explains edits to the original tables. The added analysis is documented separately in nav_check. The exploratory Sun–Abraham outputs and the November within-fund comparisons are retained for traceability. A marker denotes documented availability. A zero before a marker indicates that the document date has yet to occur. VanEck operational access during 1 October–19 November 2025 remains unverified.
