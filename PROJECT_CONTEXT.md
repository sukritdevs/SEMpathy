# SEM Automation - Coding Project Context

**Last Updated**: 2026-08-09
**Project Status**: Active - Planning/Initial Development
**Primary Developer**: [Your Name]
**Language/Tech Stack**: R Shiny
**Purpose**: Automated structural equation modeling pipeline for psychological research

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🎯 Project Overview
**Problem Solved**: 
Need for streamlined, reproducible SEM workflow that reduces technical barriers and allows researchers to focus on model specification and interpretation rather than coding syntax and output formatting.

**Target Users**: 
Researchers and graduate students conducting SEM analysis who want a user-friendly interface for model estimation, evaluation, modification, and reporting.

**Core Functionality**: 
- Guided model specification with drag-and-drop or pathway interface
- Automated estimation with multiple estimators (ML, MLR, WLSMV, Bayesian)
- Comprehensive model fit assessment with multiple indices
- Modification indices and expected parameter change guidance
- Model comparison tools (nested and non-nested)
- Power analysis and sample size planning
- Mediation and moderation analysis
- Interactive visualization of path models
- Automatic APA-style results generation
- Batch processing for multiple groups or datasets

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ������ ���� �� ���� �� �� 📊 Current Status
**Development Phase**: Planning/Initial Development
**Progress Percentage**: 20% complete (basic structure and planning done)
**Timeline**: 
- Started: July 2026
- Last Major Update: July 2026 (project initialized)
- Next Milestone: September 2026 - Basic model specification and estimation interface

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🔧 Technical Specifications
### Dependencies
**Primary Language**: R 4.3+
**Key Packages/Libraries**: 
- `shiny`: Web application framework
- `shinyjs`: Enhanced JavaScript interactions
- `lavaan`: Primary SEM estimation package
- `semPlot`: Path diagram visualization
- `semTools`: Useful tools for SEM (mediation, invariance, etc.)
- `MVN`: Multivariate normality assessment
- `psych`: Descriptive statistics
- `ggplot2`: Visualization
- `plotly`: Interactive plots
- `dplyr`: Data manipulation
- `DT`: Interactive tables
- `htmltools`: Custom HTML outputs
- `rmarkdown`: Report generation

**System Requirements**: 
- R 4.0+ with above packages
- Moderate RAM (SEM can be memory intensive with large models)
- Works on Windows, macOS, Linux

### Architecture
**File Structure**: 
```
/ (root)
- app.R: Main Shiny application
- /R: Helper functions
  - sem_functions.R: Core SEM estimation and testing
  - visualization_functions.R: Path diagrams and plots
  - validation_functions.R: Model fit assessment and assumptions
  - report_functions.R: Automatic report generation
  - power_functions.R: Power analysis and sample size planning
  - utils.R: Utility functions
- /www: Static assets (CSS, JS, images)
- /tests: Test scripts
- DESCRIPTION: Package metadata
- plan.txt: Development roadmap

**Key Components**: 
- **Data Input & Preprocessing**: Upload, validation, scoring, missing data handling
- **Model Specification Interface**: Visual or guided pathway creation
- **Estimation Engine**: Multiple estimators with automatic selection guidance
- **Model Fit Assessment**: Comprehensive fit indices with interpretation guidelines
- **Modification Guidance**: MI and EPC for model improvement
- **Model Comparison**: Nested and non-nested comparison tools
- **Mediation/Moderation**: Specific effects and interaction testing
- **Power Analysis**: Sample planning and post-hoc power
- **Visualization Engine**: Publication-quality path diagrams
- **Report Generator**: APA-style results with tables, figures, and interpretation
- **Results Manager**: Save/load sessions, export options

### Data Handling
**Input Data**: 
- Accepts CSV, Excel, RData, SPSS, SAS formats
- Expected format: rows = respondents, columns = variables
- Variables should be scored appropriately (continuous, binary, ordinal, count)
- Missing data handled according to user selection and estimator capabilities

**Output Data**: 
- Parameter estimates (loadings, paths, intercepts, variances)
- Standard errors and confidence intervals
- Model fit indices (CFI, TLI, RMSEA, SRMR, etc.)
- Standardized solutions
- R-squared values for endogenous variables
- Modification indices and expected parameter change
- Mediation effects (direct, indirect, total)
- Moderation effects (interaction terms, simple slopes)
- Visualizations (downloadable path diagrams, plots)
- Reports (HTML, Word, or PDF formats)

**Storage**: 
- Session-based temporary storage for active analysis
- Export options for saving results
- Project files store code and configuration only

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🚀 Installation & Setup
### Prerequisites
- R 4.0+ installed
- Basic familiarity with R and package installation

### Installation Steps
1. Copy project directory to desired location
2. Open in RStudio
3. Run `install_packages.R` to install dependencies
4. Launch with `shiny::runApp("app.R")`

### Configuration
- Modify `app.R` to change default estimation parameters
- Adjust upload limits in Shiny if needed
- Customize default visualization themes via www/custom.css
- Set default fit indices to display in report_functions.R

## ���������� �������� ������ ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ���� ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 💻 Usage Guide
### How to Run
```
# In RStudio:
1. Open project folder
2. Open app.R
3. Click "Run App" button

# Or from command line:
R -e "shiny::runApp('D:/1 Work/1 Coding Project/SEM Automation/app.R')"
```

### Interface Overview (Planned)
1. **Data Upload**: Load dataset and configure variables
2. **Variable Preparation**: Handle missing data, create composites/scores, assess distributions
3. **Model Specification**: Build path model via interface (drag-and-drop, menu-based)
4. **Estimation**: Choose estimator, run model
5. **Model Evaluation**: Assess fit, examine parameters, check assumptions
6. **Model Modification**: Use MI/EPC to improve fit (theoretically justified)
7. **Mediation/Moderation**: Test specific indirect effects or interactions
8. **Comparison**: Compare nested/non-nested models or groups
9. **Power Analysis**: Plan sample size or evaluate existing power
10. **Visualization**: Generate and customize path diagrams
11. **Report Generation**: Create APA-style results document

### Common Workflows
**Workflow 1**: Confirmatory Factor Analysis
1. Upload dataset with indicator variables
2. Prepare composites or use raw indicators
3. Specify measurement model via interface
4. Select appropriate estimator (ML for normal, WLSMV for ordinal)
5. Run estimation
6. Evaluate model fit (CFI>0.95, RMSEA<0.06, etc.)
7. Examine factor loadings and validity
8. Optionally test measurement invariance across groups
9. Generate report with factor loadings, fit indices, and validity evidence

**Workflow 2**: Structural Model Testing
1. Upload dataset with predictors, mediators, outcomes
2. Prepare variables as needed
3. Specify full structural model (measurement + structural paths)
4. Choose estimator based on variable types
5. Run estimation
6. Assess overall model fit
7. Examine path coefficients and significance
8. Test specific indirect effects (mediation)
9. Test interaction effects (moderation) if hypothesized
10. Compare to alternative models if applicable
11. Generate comprehensive report

**Workflow 3**: Model Development and Refinement
1. Start with theoretical model based on literature
2. Estimate initial model
3. Examine modification indices for theoretically justifiable improvements
4. Evaluate expected parameter change
5. Compare alternative models using fit indices and parsimony
6. Test for mediation/moderation as needed
7. Finalize model and prepare for reporting

### Parameters & Options
- **Estimator**: ML, MLR, WLSMV, DWLS, ULS, BLVS (Bayesian)
- **Missing Data Handling**: FIML, available case, multiple imputation (depending on estimator)
- **Variable Types**: Continuous, ordinal, count, combinations
- **Model Specification**: Latent variables, observed variables, interactions, nonlinear terms
- **Fit Indices**: Which to report and cutoff values for interpretation
- **Modification Threshold**: MI value for consideration (typically >3.84 or >10)
- **Bootstrapping**: For indirect effects and confidence intervals
- **Group Analysis**: Multi-group SEM for measurement invariance
- **Power Analysis**: Alpha, power, effect size for sample planning

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ������ ���� �� ���� �� �� 📈 Current Features & Limitations
### Implemented Features
- Project structure and basic files created
- Dependency list identified
- Planning documentation initiated
- Core conceptual framework established

### Known Limitations
- **Early Stage**: Most functionality not yet implemented
- **Dependency Installation**: Need to verify all packages install correctly
- **Interface Design**: User experience still to be developed
- **Estimator Integration**: Need to test all planned estimators
- **Assumption Checking**: Need to implement comprehensive diagnostics
- **Report Flexibility**: Template-based reports may need customization
- **Complex Modeling**: Advanced SEM growth curves, mixture models not planned for v1

### Planned Enhancements (v1.0 - Target: Dec 2026)
- Basic model specification interface
- ML and WLSMV estimation with standard output
- Core fit indices calculation and interpretation
- Basic path diagram visualization
- Simple report generation
- Data preprocessing basics
- Mediation analysis with bootstrapping
- Moderation/interaction testing

### Planned Enhancements (v2.0 - Target: Jun 2027)
- Additional estimators (Bayesian, DWLS, ULS)
- Advanced model specification (nonlinear, latent interactions)
- Comprehensive modification guidance
- Power analysis and sample size planning
- Measurement invariance testing (configural, metric, scalar)
- Advanced visualization options
- Batch processing capabilities
- Export to multiple formats (lavanat, Mplus, etc.)
- Model saving/loading
- Assumption checking (normality, linearity, etc.)

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🐞 Troubleshooting
### Anticipated Issues
**Issue 1**: "Model fails to converge or reports negative variances"
- **Likely Cause**: Model misspecification, insufficient sample size, or estimator issues
- **Planned Solution**: Guide to check model identification, increase sample size, try different estimators

**Issue 2**: "Estimator not available for variable types"
- **Likely Cause**: Trying to use ML with heavily ordinal data or WLSMV with continuous
- **Planned Solution**: Automatic estimator recommendation based on variable types

**Issue 3**: "Path diagram overlaps or is illegible"
- **Likely Cause**: Automatic layout algorithm issues or complex models
- **Planned Solution**: Manual layout adjustment, 
- **Planned Solution**: Manual layout adjustment, node size control, and alternative layout algorithms

**Issue 4**: "Bootstrapping for mediation fails or takes too long"
- **Likely Cause**: Too many bootstrap samples, complex model, or convergence issues
- **Planned Solution**: Adaptive bootstrapping, convergence monitoring, and parameter limits

### Debugging Tips
- Start with simple models to verify basic functionality
- Check R console for detailed error messages from lavaan
- Use browser developer tools for frontend/UI issues
- Test individual R functions in isolation before using in Shiny
- Validate with known datasets from literature or examples

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� ������ ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 📚 Integration with Research
### Supported Research Projects
- **Risk Taking Parental Variables Model**: Test full mediation model with latent variables
- **DAST Scale Validation**: CFA and bifactor modeling of DAST items
- **Substance Use Network Analysis**: Compare network findings to latent variable models
- **Appearance Concern, GAD, PHQ Survey**: Test bifactor or multidimensional models
- **DERS Network Analysis**: Compare network centrality to latent factor importance
- **Personal Thesis Work**: General SEM capabilities for thesis chapters

### Typical Use Cases in Research
**Use Case 1**: Measurement Model Validation
- **Input data needed**: Indicator variables for latent constructs
- **Processing performed**: CFA model specification and estimation
- **Output generated**: Factor loadings, fit indices, reliability, validity evidence
- **How used**: Establish validity of measurement instruments before structural modeling

**Use Case 2**: Structural Theory Testing
- **Input data needed**: Predictors, mediators, outcomes as latent or observed variables
- **Processing performed**: Full SEM with measurement and structural components
- **Output generated**: Path coefficients, fit indices, indirect effects, variance explained
- **How used**: Test theoretical predictions about variable relationships

**Use Case 3**: Measurement Invariance Assessment
- **Input data needed**: Same measures administered to different groups (e.g., gender, time)
- **Processing performed**: Multi-group SEM with incremental constraints
- **Output generated**: Fit indices for configural, metric, scalar, strict invariance
- **How used**: Determine if constructs are measured equivalently across groups

**Use Case 4**: Longitudinal Modeling
- **Input data needed**: Same variables measured at multiple timepoints
- **Processing performed**: Cross-lagged panel model, latent growth curve, or simplex model
- **Output generated**: Stability coefficients, change parameters, developmental trajectories
- **How used**: Study how variables influence each other over time

### Data Flow Example
1. Researcher collects data on parenting variables, impulsivity, and risk-taking from 400 adolescents
2. CSV file uploaded to SEM Automation tool
3. Variable preparation: create composite scores or use parceling for latent variables
4. Model specification: 
   - Latent Parental Monitoring (3 indicators)
   - Latent Parental Warmth (3 indicators) 
   - Latent Parental Conflict (3 indicators)
   - Latent Impulsivity (4 indicators)
   - Observed Risk-Taking (composite or single indicator)
   - Specify paths: Parental Factors → Impulsivity → Risk-Taking
5. Estimation: Choose WLSMV due to ordinal indicators, run model
6. Model evaluation: 
   - Check fit indices (CFI=0.94, TLI=0.92, RMSEA=0.05, SRMR=0.04)
   - Examine factor loadings (all >0.60, p<.001)
   - Examine structural paths (significant indirect effect via impulsivity)
7. Model modification: Check MI (none >10 theoretically justified)
8. Mediation analysis: Bootstrap CI for indirect effect ([0.08, 0.15])
9. Visualization: Generate path diagram with standardized coefficients
10. Report: Create APA-style document with measurement model, structural model, and mediation results
11. Interpretation: Discuss support for mediation model, limitations, and implications
12. Incorporate into thesis: methods (software, estimator, model), results (tables/figures), discussion

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� �������� ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ������ �� �� 🔄 Maintenance & Updates
### Update Procedure
1. Copy project directory to backup location with date
2. Pull latest changes (if using version control)
3. Run install_packages.R to update dependencies
4. Test with example datasets from previous projects
5. Validate key functions produce expected outputs
6. Deploy updated version

### Backup Strategy
- Manual copy of project folder to external drive weekly
- Important versions archived with date and feature description
- Consider setting up automatic cloud backup for active work

### Version Control
- Initially using manual backup system
- Plan to initialize git repo with appropriate .gitignore for better change tracking
- Consider tagging releases for version management

## ���������� �������� �������� ������ �������� ������ ������ ���� �������� ������ ������ ���� �������� ���� ���� �� �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ������ �� �� 📖 Quick Reference
### Frequently Used Commands
- `R -e "shiny::runApp('app.R')" `: Launch from command line
- `source("install_packages.R")`: Install/update dependencies
- `Rscript test_sem.R`: Run validation tests (if available in /tests)

### Key File Locations
- **Main Application**: `D:\1 Work\1 Coding Project\SEM Automation\app.R`
- **Helper Functions**: `D:\1 Work\1 Coding Project\SEM Automation\R\`
- **Installation Script**: `D:\1 Work\1 Coding Project\SEM Automation\install_packages.R`
- **Development Plan**: `plan.txt` - Roadmap and completed features
- **Example Outputs**: None yet (early stage)
- **Sample Data**: Check for example datasets or use upload feature

### Helpful Resources
- **Internal doc**: `plan.txt` - Development roadmap and completed features
- **External resource**: `lavaan` package tutorial and documentation for SEM theory
- **Example models**: Built-in examples or create from pilot data
- **Methodology guide**: Consider creating quick reference for estimator selection and fit index interpretation
---
*Update this file when significant changes occur or before handing off to another developer/AI model.*