# Analysis outputs

The R pipeline creates the following local outputs.

| Directory | Contents |
| --- | --- |
| step01 | Valid purchase lines, orders, and cleaning checks |
| step02 | Purchase occasions, gaps, survival endpoints, and boundary tests |
| step03 | Descriptive tables and Kaplan–Meier estimates |
| step04 | Development M1 fit, splines, diagnostics, and contrasts |
| step05 | Development M2 covariates, intervals, fit, diagnostics, and contrasts |
| step06 | Out-of-time prediction and evaluation, including event-support checks |
| step07 | Customer segmentation, risk tiers, lift, profiles, and revenue scenario |
| figures | PDF versions of the report figures |

Stages use the data and models produced by preceding stages. See the repository
README for stage-specific commands. Generated results are kept outside version
control.
