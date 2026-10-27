# Synthetic data dictionary

All rows in `data/synthetic/hope_diary_synthetic.csv` are artificial.

| Variable | Level | Description |
|---|---|---|
| `synthetic_id` | person | Artificial identifier (`SYN0001`, etc.) |
| `day` | day | Planned diary day, 1–7 |
| `age` | person | Artificial age in years |
| `sex` | person | Artificial category (`female` or `male`) |
| `observed` | day | Whether the synthetic daily record is observed |
| `hope` | day | Artificial state-hope mean, approximately 1–8 |
| `stress` | day | Artificial examination-stress response, approximately 1–10 |
| `need` | day | Artificial brief need-satisfaction mean, approximately 1–6 |
| `positive_affect` | day | Artificial positive-affect mean, approximately 1–6 |
| `negative_affect` | day | Artificial negative-affect mean, approximately 1–6 |

The generator uses a fixed random seed and a programmed multilevel correlation
structure. It was not fitted to, sampled from, or row-matched with the empirical
participant-level dataset. Its sole purpose is executable demonstration.
