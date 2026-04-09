# Professional Development Timeline

R script for generating a career development timeline visualization using ggplot2. Created for HM435: Senior Professional Practice Experience (Module 3, Objective 3) at Fisher College.

## Output

The script produces a horizontal timeline spanning 2026 to 2034 with color-coded milestones across three categories (credentials, education, career) and a fourth visual treatment for conditional milestones. Labels stagger above and below the axis to avoid overlap.

## Requirements

- R (>= 4.0)
- ggplot2
- ggrepel
- scales

## Usage

```bash
Rscript career_timeline.R
```

This will produce `career_timeline.png` (16 x 7 inches at 300 DPI) in the working directory.

## Customization

All milestone data lives in the `milestones` data frame near the top of the script. To adapt this for your own career timeline, edit the `date`, `label`, `category`, `conditional`, and `nudge` columns. Positive `nudge` values place labels above the axis and negative values place them below.

The color palette uses earth tones defined at the top of the script. Change `col_credential`, `col_education`, `col_career`, and `col_conditional` to suit your preferences.

## License

MIT

## Author

Andrew R. Crocker
