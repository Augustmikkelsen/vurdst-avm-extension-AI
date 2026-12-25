# Paper 4: apartments and summer houses

**Working title:** *One valuation model for houses, apartments and summer houses? Sharing location information across property types*

Status: plan and first tests. The modelling file `model_dataset.rds` holds houses
and house lots only, but the unfiltered files in the same
[Zenodo record](https://zenodo.org/records/21359555) also hold apartments,
summer houses and lots in summer house zones. `build_types.R` picks them out.
Everything in this folder rests on public sources and that record. Result tables
are written to `output/paper4/` and are not tracked.

## 1. Question

Papers 1 and 2 value detached and semi-detached houses and their lots. Two
property types are missing:

- **Apartments** sell often, but the land under them hardly ever sells on its own.
- **Summer houses** sell less often, in areas with few other sales, and for
  partly different reasons.

The paper asks three questions.

1. **Property values.** How much should a model for one type borrow from the
   others, and does the answer depend on how many sales the type has nearby?
2. **Lot values.** Can the relation between the price of a standard house and
   the price of a lot be carried from houses to summer houses?
3. **Land under apartments.** How can land that is hardly ever sold on its own be
   valued, and what data could test the result?

## 2. Why it matters

- **Law.** Under [section 19 a of the property valuation act](https://danskelove.dk/ejendomsvurderingsloven/19a),
  the land value of a flat is its standardised value less a building value. The
  building value per square metre is that of a standardised single-family house
  with the same standardised value per square metre. Summer flats use
  standardised summer houses instead (subsection 6). A [note by the
  parliament's administration](https://ft.dk/samling/20241/almdel/BOU/bilag/28/2985758.pdf)
  (February 2025) restates the rule, and says that the same method is used for
  the land under rental and cooperative housing. The question thus reaches well
  beyond owner-occupied flats.
- **Scarcity.** The ministry describes sales of undeveloped land for owner-occupied
  flats as very limited ([Skatteøkonomisk Redegørelse 2021, ch. 5](https://svmn.dk/media/Skatteministeriet/Dokumenter/PDF'er/Regnemetoder_-_kapitler_af_Skatte%C3%B8konomisk_Redeg%C3%B8relse/sr21-kap-5.pdf), p. 183).
- **Summer houses have a curve of their own**, based on lot sales, estate agents'
  appraisals and sales for demolition ([Den juridiske vejledning H.A.5.2.4](https://info.skat.dk/data.aspx?oid=2296678)).
  The [standard summer house](https://www.vurderingsportalen.dk/ejerbolig/vurdering/forstaa-din-vurdering/grundvaerdi-hus/grundvaerdikurven-for-huse)
  is from 1980, wooden and 80 m2. Where a plan allows both uses, both curves are read and the higher value applies.

## 3. What is known

| Topic | Source | Point |
|---|---|---|
| One model or several | Schulz & Wersing (2021), *J. Property Research* 38(2) | Aberdeen. For splines, training on all types or on each type gives nearly the same accuracy for flats and detached houses. Tested with plenty of sales of every type, not under scarcity |
| Separate models in official use | Statistics Norway (2026), [Notater 2026/48](https://www.ssb.no/priser-og-prisindekser/boligpriser-og-boligprisindekser/artikler/modell-for-beregning-av-boligformue2026/_/attachment/inline/124f9cb6-8184-4b5b-b2ae-961e4fb39da8:a77221a8433a05d768605e336a91af28b3245c45/NOT2026-48.pdf) | Values for the wealth tax. A separate regression for each dwelling type and area, 1,302 in all, on 899,128 sales. In ten-fold cross-validation 88.7% of flats, 87.3% of small houses and 68.8% of detached houses are within 20% of the price. The note does not say how the folds are drawn, and reports no test of a joint model |
| Segmentation | Goodman & Thibodeau (2003), *J. Housing Economics* 12(3), [text](https://allengoodman.wayne.edu/Research/PUBS/Seg_pred.pdf) | Dallas, single-family homes only. Separate models for submarkets predict better than one pooled model, and how the submarkets are drawn matters little. Segments are places, not property types |
| Sharing across districts | Zhang et al. (2021), KDD, [arXiv 2107.05180](https://arxiv.org/abs/2107.05180) | Multi-task network with one output layer per district |
| Transfer to new places | Kmen, Navratil & Giannopoulos (2026), *Transactions in GIS* 30(1), [record](https://repositum.tuwien.at/handle/20.500.12708/227052) | New flats in Vienna, valued in areas and a city the model has not seen. Transfer between places, for one property type (abstract only) |
| Land under flats | Diewert & Shimizu (2016), *Regional Science and Urban Economics* 60 | Tokyo. Site area split between units by a mix of equal shares and floor area. Structure value from a building cost index. The land price rises with the floor |
| One curve per type | Peltola & Korpela (2022), FIG Congress, [paper](https://fig.net/resources/proceedings/fig_proceedings/fig2022/papers/ts02d/TS02D_peltola_korpela_11540.pdf) | Finland, for taxation. Logs of land prices on logs of dwelling prices across areas, with separate relations for flats to multi-family lots, houses to house lots and holiday homes to holiday home lots. Only the first is shown: elasticity 1.48 in Helsinki, usually 1.7 to 3 elsewhere, per m2 of permitted floor area. No test on held-out sales reported. *The closest precedent* |
| Land under flats as a residual | Amsterdam, [policy rules for ground leases 2024](https://zoek.officielebekendmakingen.nl/gmb-2023-564551.pdf) | Land share is assessed value less rebuilding cost, over assessed value, averaged by street and separately for single- and multi-family homes, and held between 5% and 49% |
| Land from rents | Füss, Koller & Weigand (2021), *Land* 10(4) | Zurich. Land values from rents where the permitted floor area binds; compared with land transactions |
| Permitted density | Brueckner, Fu, Gu & Zhang (2017), *REStat* 99(4) | China. Elasticity of land price with respect to the permitted floor area ratio, about 0.75 for housing and lower in matched pairs |
| Holiday homes | Norwegian Ministry of Finance (2021), [consultation paper](https://www.regjeringen.no/contentassets/e9f862f850474dca89826e25e4b01314/horingsnotat-nytt-verdsettelsessystem-for-fritidsboliger-i-formuesskatten.pdf) | A national machine learning model; about half of the values within 20% of the price. The work was [stopped in April 2026](https://www.regjeringen.no/no/dokumenter/arbeid-med-ny-modell-for-formuesverdsettelse-av-fritidsboliger/id3156990/) |
| Danish summer houses | Hjalager et al. (2022), *Land Use Policy* 118; Hjalager et al. (2023), [doi 10.1007/s10901-023-10047-9](https://doi.org/10.1007/s10901-023-10047-9) | About 183,000 second homes in 2020 and register trades since 1992. Descriptive, with no valuation model |

**Gap.** We found no study that varies the scarcity of one property type and
measures what the other types add (transfer studies move between places), and none that tests a transfer from house
lots to apartment land on held-out sales of such land. Neither a national model
for holiday homes nor a land value curve per property type is new. Several entries were read through an automated
reader. Check them against the originals before citing.

## 4. Method

**Property values.** For dwelling *i* of type *t* at location *x*:

    log P_i = a_t + b_t * L(x_i) + D_t(x_i) + f_t(structure_i) + g_t(date_i) + e_i

`L` is a location index shared by all types, `b_t` how strongly a type responds
to it, and `D_t` the type's own departure from it, shrunk towards zero. The
models to compare are special cases:

| Model | Restriction |
|---|---|
| Separate models | nothing shared |
| Transfer with level and slope | `D_t = 0`, `L` estimated on the source type |
| Joint, common terms | `b_t = 1`, `D_t = 0`, common `f` and `g` |
| Joint, own departures | all terms, with `D_t`, `f_t` and `g_t` penalised |

Boosted trees with the type as a variable are the opposite benchmark: one big
model with nothing imposed. If they gain from pooling where the joint additive
model does not, the additive formula is the limit and not the types.

The size of `D_t` shows how much the types really differ. It should be allowed
to depend on the distance to the nearest sale of the same type.

**Summer house lots.** Paper 2's matched experiment repeated with summer houses:
the same lot model with and without the price of a standard summer house, and a
third version with the curve of ordinary houses.

**Land under apartments.** The design for this part is not written up here yet.

## 5. Tests

With the real types:

| # | Test | Script |
|---|---|---|
| R1 | Accuracy for apartments, summer houses and houses with 200 up to all of their sales known: a model of their own, a model of the other types, and one big model | `real_types.R` |
| R2 | The same with no sales of the type in the municipality, over five ways of splitting the municipalities | `real_types.R` |
| R3 | One location index? Correlation between the types' location values, with a check of how reliable they are. Effects of size and age by type | `type_effects.R` |
| R4 | Paper 2's matched experiment for summer house lots: the same lot model with no house price, the price of a standard summer house, and that of a standard ordinary house. Then with nearby lot sales removed, against as many removed at random | `summer_lots.R` |
| R5 | How many sales in the municipality itself does a type need? From 0 to 250 of them known, for a model of its own, the same with the other types' value as one more variable, and one big model | `local_sales.R` |
| R6 | Additive models: location from the type's own sales, from the value of a standard house, from a common map, or from a common map with penalised departures. Then a finer map and nearby sales, against the trees | `additive_types.R` |
| R7 | How accurate can values be? For homes sold twice, one big model against the earlier price carried forward | `repeat_sales.R` |
| R8 | Each year's sales valued with earlier sales only, with and without local sales of the type | `forward.R` |
| R9 | The gain by how many sales a municipality really has, and with the number of trees chosen on whole municipalities | `scarce_places.R` |

With groups of houses in place of a scarce type (semi-detached houses, small
houses by the coast, small homes in cities). They show how sharing works in an
additive model and when the types are close relatives:

| # | Test | Script |
|---|---|---|
| S1 | Own, transferred and joint additive models with 200 up to all sales known, and with none in the municipality | `type_transfer.R` |
| S2 | The same with boosted trees | `one_big_model.R` |
| S3 | Lot curve estimated on ordinary lots and carried to coastal, dense and rural-zone lots | `lot_transfer.R` |

Still to do:

| # | Test | Needs |
|---|---|---|
| N1 | Land under apartments against site prices per m2 of permitted floor area, with the developer's costs modelled | D3, D4 |
| N2 | Neighbouring flats and houses: land value per m2 on both sides of a plan boundary | D5 |

## 6. Data to obtain

| # | Data | Needed variables | Where |
|---|---|---|---|
| D1 | More about each dwelling | Flats: **floor, lift, balcony, registered allocation key, whether the sale is of a new flat**. Summer houses: **winter insulation, plot on leased land, annexes** | The raw deliveries or the building register. The sales themselves, with size, age, materials, rooms and location, are in the Zenodo record |
| D2 | Sales of summer house lots, sales for demolition, and appraisals by estate agents | Price, date, lot size, zone, plan limits; for appraisals the date and purpose | Lots are in `grundsalg.rds` (same record). The rest from the agency |
| D3 | Sales of sites for apartment buildings | Price, date, buyer type, **permitted floor area**, use, share of social housing, whether roads, drainage and VAT are included | `grundsalg.rds` has some lots in plan category 1130, but mostly in mixed plans. A usable set needs manual checks and municipal tenders |
| D4 | Building costs for apartment blocks and houses per m2, by year and region | Cost, standard, included items | Statistics Denmark's cost index gives the trend; the level needs another source |
| D5 | Plan data as polygons with dates | Category, maximum coverage, floors, adoption date | [Plandata.dk](https://www.plandata.dk) |
| D6 | Average prices per m2 for houses, flats and summer houses by area and quarter | Price, number of sales | Statistics Denmark and Finans Danmark. A check of R3 at area level |
| D7 | Published land values of flats and summer houses | Standardised value, land value, year | Individual decisions and the public valuation site. For describing the rule, not for training |

The number of clean sales in D3 decides whether N1 becomes a test or a case study.

## 7. Outline

1. **Introduction.** Many sales of flats, few of their land; few sales of summer houses. What can one type teach another?
2. **Setting.** Three property types in Danish law.
3. **Related work.** Pooling and segmentation, land under condominiums, holiday homes.
4. **Data.** Three types, their overlap on the map, and how scarce each is where.
5. **Method.** Shared location index with penalised departures. Matched comparisons. Land under flats.
6. **Results.** (a) What pooling adds and where it stops helping. (b) Summer house lots. (c) Land under flats: neighbours and site prices.
7. **Discussion.** When one model is enough, and which data an agency should collect.
8. **Conclusion.**

If site sales prove too few, part (c) becomes a paper of its own.

## 8. How to run

```bash
# Real types. build_types.R downloads 500 MB; one of the files takes more than
# 16 GB of memory to read (see the note in the script)
Rscript paper4-property-types/build_types.R
Rscript paper4-property-types/real_types.R --target="Apartment"      # xgboost; also "Summer house" and "House"
Rscript paper4-property-types/local_sales.R --target="Apartment"     # xgboost; same targets
Rscript paper4-property-types/additive_types.R --target="Apartment"  # also "Summer house"
Rscript paper4-property-types/forward.R --target="Apartment"         # xgboost; same targets
Rscript paper4-property-types/scarce_places.R --target="Apartment"   # xgboost; same targets
Rscript paper4-property-types/repeat_sales.R                        # xgboost
Rscript paper4-property-types/type_effects.R
Rscript paper4-property-types/summer_lots.R

# Groups of houses in place of a scarce type
Rscript paper4-property-types/type_transfer.R --target=semi_detached
Rscript paper4-property-types/type_transfer.R --target=coastal_small
Rscript paper4-property-types/type_transfer.R --target=urban_small
Rscript paper4-property-types/one_big_model.R --target=semi_detached   # xgboost; also the other two targets
Rscript paper4-property-types/lot_transfer.R           # after semi_detached
```

The models are fitted side by side on `--cores=4`, which needs about 15 GB of
memory; use fewer cores on a smaller machine. `type_transfer.R` took about 11 minutes for
semi-detached houses and 5 for the other groups, `real_types.R` up to an hour a type.
`--quick` uses 30,000 to 40,000 sales for a check in about a minute. Set
`OPENBLAS_NUM_THREADS=1` if R uses OpenBLAS, because the fits already run in parallel.
