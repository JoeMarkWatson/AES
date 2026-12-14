# Screened numeric synthetic inputs

The two split files contain the retained synthetic row IDs, 19 binary closed-item responses and generating theta. Four score files contain the corresponding 52 five-category candidate scores. The publication runner fits only on the training split and evaluates only the held-out split. A blank historical score denotes a missing value. Files preserve the original numeric values and ordering. The coefficient CSV is the saved parameter-only export from the cleaned 2PL training anchor.

The selection mask removed 45 training and 24 held-out synthetic cases after screening for explicit disclosures of the generating trait. Numeric data contain no human respondent rows, text fields or narrative metadata. The historical text-generation pipeline used human examples, so synthetic prose and its prompt logs are excluded in this release candidate. Rendering figures or tables requires only the aggregate `results/` data.
