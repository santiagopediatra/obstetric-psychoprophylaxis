# Analytical variable dictionary

The unit is an obstetric event. The labels below correspond to the analysis scripts. Missing values remain missing unless an explicit population restriction applies. No individual records are provided.

| Field | Definition and coding |
| --- | --- |
| P0 | Initial analytic cohort with validated exposure, 23,613 events |
| P1 | Singleton pregnancies in P0, 23,353 events |
| P1T | Singleton pregnancies with recorded gestational age of at least 37 weeks, 21,089 events |
| P2 | P1T without a recorded previous cesarean indicator, 17,776 events |
| PV | Vaginal deliveries in P1T, 15,784 events |
| PN | Live births in P1T, 20,988 events |
| PSICO | Recorded obstetric psychoprophylaxis. SI indicates at least one recorded session. NO indicates zero and is the reference. |
| SESIONES, SESIONES_CAT | Recorded count from 0 to 9. Factor levels 0, 1, 2, 3, 4, 5 and 6 or more. |
| CONTROLES | Validated number of prenatal visits. Zero is distinguished from missing. |
| EDAD_FINAL | Age proxy in years from validated age minus the difference between 2024 and delivery year. Values outside 10–55 years were set to missing. |
| ANIO, ANIO_F, ANIO_3 | Delivery year from neonatal birth, event or discharge in that priority order. Year factor or two-year bands beginning in 2018. |
| INSTRUCCION | Secondary, none/primary/basic, higher education |
| ESTADO_CIVIL | Unpartnered, married or consensual union |
| AFILIACION | Uninsured or insured |
| GRUPO_CULTURAL | Recorded cultural group, mestiza or other |
| EG, EG_SEM | Validated gestational age in weeks and completed weeks, respectively |
| TIPO_NAC, NACIDO_VIVO | Validated plurality and recorded live birth status |
| CESAREA_PREVIA | O34.2 or O75.7 in any of four admission or discharge ICD-10 fields. Absence does not establish a negative history. |
| Z356 | Z35.6 in any of those fields, descriptive only |
| CESAREA, VAGINAL | Recorded cesarean versus vaginal delivery and the vaginal eligibility indicator |
| EPISIOTOMIA | Recorded episiotomy in vaginal deliveries. Structurally inapplicable to cesareans. |
| OASIS, DESGARRO_CUALQUIERA | Third- or fourth-degree tear and any recorded perineal tear, respectively |
| HEMORRAGIA | Recorded postpartum hemorrhage, without a measured volume in this analysis |
| APEGO_PRECOZ | Recorded early skin-to-skin contact |
| LACTANCIA_1H, PINZAMIENTO_OPORTUNO | Breastfeeding within one hour and timely cord clamping |
| APGAR5_MENOR7 | Five-minute Apgar score below seven in the first newborn. The analysis excludes 2021 for structural missingness. |
| REANIMACION | Recorded neonatal resuscitation, with a documented recording concern |
| UCI_MATERNA | Maternal destination recorded as intensive care |
| ACOMPANAMIENTO, POSICION_NO_SUPINA | Labor companion present and position other than supine or lithotomy |
| previa, gest, present, O99 | Post hoc indicators for O10 or O24.0–3, O13–15 or O24.4, O32 and the O99 family, respectively |

Binary outcomes use 1 for the recorded event and 0 for its absence among evaluable records. In the exported tables, N is the analysis denominator, eventos the event count, RP_aj or RRa the adjusted risk ratio and LI and LS the confidence limits. DR is a risk difference in percentage points. For the categorical figure, N in Detalle is the category count and N in Wald is the panel total. Each row of Modelos uses the complete model denominator. The dictionary describes analytical fields rather than the identifiable source form.
