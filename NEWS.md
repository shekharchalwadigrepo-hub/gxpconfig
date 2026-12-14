# gxpconfig 0.1.0

## Initial release

- Snapshot LLM configuration and R environment
- Generate configuration certificates (JSON + Markdown)
- Helper to recommend or enforce safer settings (temperature = 0, fixed seed)
- `compare_configs()` to highlight differences between two snapshots
- `check_policy()` for simple policy validation (temperature, seed, allowed models)
- `config_hash()` for integrity fingerprint of core settings
- Optional `attach_to_audit_session()` for unified archiving with auditllm
- Full examples vignette covering main scenarios
- LICENSE uses the official CRAN MIT template
- Designed to complement `auditllm` and `clinChat`
