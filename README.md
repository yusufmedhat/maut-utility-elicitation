# On the Assessment of Component Utilities within Multi-Attribute Utility Theory

Companion code repository for my Master's thesis (Master in Data Science, Universidad Politécnica de Madrid), which studies component utility elicitation methods for Multi-Attribute Utility Theory (MAUT) and their integration into **WEB-MAUT-DSS**.

This repository contains the two standalone R Shiny applications developed and validated in the thesis.

## Contents

```
.
├── install.R                     # installs all R package dependencies
├── fitradeoff-app/
│   └── app.R                     # FITradeoff intracriteria elicitation tool
└── uta2-sensitivity-app/
    └── app.R                     # UTA II robustness & sensitivity analysis tool
```

## 1. FITradeoff Intracriteria Elicitation App

Implements the intracriteria elicitation procedure used by FITradeoff: marginal utility functions are constructed through a sequence of recursive interval-narrowing ("midpoint") questions, governed by an explicit stopping rule (SR) and two consistency checks (CCA, CCB), rather than the fixed three-point schedule of the classical bisection method.

This application was validated against the official FITradeoff software under an identical experimental configuration (see Chapter 4 of the thesis).

**Run it:**
```r
shiny::runApp("fitradeoff-app")
```

## 2. UTA II Robustness & Sensitivity Analysis App

Implements the UTA II linear programming model (Siskos, 1980), used here as a **post-elicitation robustness and sensitivity analysis** layer rather than a primary elicitation method. Given a set of already-elicited, fixed marginal utility functions and a holistic ranking of reference alternatives, it estimates:

- the criterion weight(s) that best reproduce the ranking (baseline LP solution),
- the range of weights compatible with that ranking (post-optimality stability interval),
- a "centroid" robust weight, and a qualitative sensitivity-risk label (Low/Medium/High).

**Run it:**
```r
shiny::runApp("uta2-sensitivity-app")
```

## Setup

1. Install R (≥ 4.0) from [CRAN](https://cran.r-project.org/).
2. Clone this repository:
   ```bash
   git clone https://github.com/<your-username>/<repo-name>.git
   cd <repo-name>
   ```
3. Install dependencies:
   ```bash
   Rscript install.R
   ```
4. Run either app as shown above.

## Thesis

The full written thesis, including the theoretical review, validation methodology, and results discussed here, is available on request / [link to thesis if published].

## Author

Youssef Ahmed — Master in Data Science, Universidad Politécnica de Madrid
Supervisor: Antonio Jiménez-Martín (Departamento de Inteligencia Artificial, UPM)
Co-supervisor: María Jesús Rufo Bazaga (Departamento de Matemáticas, Universidad de Extremadura)

## Acknowledgements

This Master Final Project was supported by the Agencia Estatal de Investigación (AEI), Ministerio de Ciencia, Innovación y Universidades (Spain), under Project PID2024-155179NB-C22.

## License

No license has been assigned yet (pending confirmation with the thesis supervisor regarding institutional/grant IP policies). Until then, all rights are reserved by default — please do not reuse or redistribute this code without permission.
