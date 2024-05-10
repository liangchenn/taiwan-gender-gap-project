# Note on Data

## OPDTE

- 門診檔案 (OPDTE) 為年月切分
    - 格式：{民國年度}{月份}_{suffix}.parquet 
    - e.g. `NHI_OPDTE10001_10.parquet`


### Identifier Columns

- `ID`
    - 病人身分證號加密後 hash 值

- `PRSN_ID`
    - 病人身分證號加密後 hash 值
    - 可對應 enrollment 檔案中的 {ID, ID1}

- `HSOP_ID`
    - 醫事機構代號，不因縣市合併變更


### Characteristics

- `ID_S`, `PRSN_S`
    - Gender {1: male, 2: non-male, 9: unknown}

- `ID_ROC`

- `CITY`

### Date Columns

- `FEE_YM`:
    - 費用產生年月

- `FUNC_DATE`:
    - 看診日期
    - 若醫院方遲報，可能被放在不同的門診檔案
    - 實際上遲報一年內的數量不少


### Metric Columns

- `TREAT_DOT`
    - 診療明細點數

- `DIAG_DOT`
    - 診察費點數

- `DRUG_DOT`
    - 用藥明細點數
    - 以給藥日期申報

- `DSVC_DOT`
    - 藥事服務點數

- `T_DOT`
    - 合計點數
    - `T_DOT =  = DRUG_DOT + TREAT_DOT`

- `PART_DOT`
    - 部分負擔金額