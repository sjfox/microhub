What kind of numbers is your value column?

**Counts** are case counts, hospital admissions or similar: whole numbers of zero or more with no upper limit. This is the default.

**Proportion (0-1)** is a share, such as test positivity or the fraction of emergency visits for an illness. Enter it as a fraction between 0 and 1 (0.42, not 42 or 42%).

With **Proportion**, every model keeps its forecasts between 0 and 1, and forecasts are no longer rounded to whole numbers. A population column, if your data have one, is ignored, because it only applies to counts.

FourCAT does not support proportions yet; don't use it with this setting.
