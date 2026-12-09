# Revision history for ask-validation

## 0.1.0.0 -- 2026-12-09

* Initial release.
* Applicative `Validation` collecting all field errors in a single pass.
* Built-in validation rules (`notBlank`, `minLength`, `maxLength`, `email`, `minValue`, `maxValue`, `oneOf`, `matchesRegex`, etc.).
* Integration with `Ask.Core.Error` via `validateOrAbort` for structured HTTP 422 responses.
