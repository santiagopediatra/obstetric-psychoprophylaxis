# Restricted data

Each row represents an obstetric event. Clinical records, linked dates, free text, row keys, workbooks and fitted model objects are excluded from this distribution. The individual records are held under institutional oversight. Access requests go to the corresponding author and require prior authorization from CEISH-HGDC (CEISH-HGDC-2024-007). Approval is not guaranteed.

Authorized analysts should work in a secure offline copy and supply these inputs at the project root.

- `bases_limpias/BASE_OBSTETRICA_LIMPIA_2018_2023.rds` contains 23,621 cleaned events.
- `bases_limpias/COHORTE_PSICOPROFILAXIS_2018_2023.rds` contains 23,613 eligible events.
- `CALDERON_TOTAL 2018-2023.csv` is required by the full reporting workflow for a source count check.

The original CSV alone is insufficient to reconstruct the validated columns. No conversion procedure from the original spreadsheet export to the two cleaned objects was identified. The project uses no synthetic substitute. Generated audit reports and intermediate objects must remain within the authorized environment.
