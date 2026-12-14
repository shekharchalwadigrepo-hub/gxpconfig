# gxpconfig

**Lock and certify the AI settings you used in R.**

Useful in pharma / regulated work when you need to show exactly which model, temperature, and environment were used.

## What it records

- Model and provider
- **Temperature** (how random the AI was — 0 = most repeatable)
- Seed
- R version and key package versions
- Optional system prompt hash

Then it creates a simple certificate (Markdown + JSON).

## Installation

```r
# install.packages("path/to/gxpconfig_0.1.0.tar.gz", repos = NULL, type = "source")
```

## Simple example

```r
library(gxpconfig)

cfg <- capture_config(
  provider = "ellmer",
  model = "claude-3-5-sonnet",
  temperature = 0,          # most repeatable
  seed = 42,
  project = "STUDY-001"
)

print(cfg)
enforce_safe_settings(cfg$temperature, cfg$seed)
export_certificate(cfg, study_id = "STUDY-001")
```

## Temperature in one line

**Temperature = 0** → AI gives more consistent answers (recommended for GxP).  
Higher temperature → more creative / variable answers.

## License

MIT
