# Congress Ribbons

Inspired by XKCD’s *Congress* (https://xkcd.com/1127/), I was interested in
what the house and senate look like in the years since it was published (2012).

## Initial Prompt

The script was written by ChatGPT 6.2.  This prompt was backprompted from a
longer conversation that also provided the data for `Hall_members.csv` and
`Sall_members.csv`.

> Write a standalone base R script that reads Voteview’s `Hall_members.csv` and `Sall_members.csv` and saves an SVG with
> side-by-side House and Senate ribbon charts inspired by XKCD’s *Congress*. Put the newest Congress at the top, Democrats
> to the left of zero, and Republicans to the right. Make ribbon widths proportional to roster counts and shade by
> absolute Nokken–Poole dimension 1 using bands below 0.35, 0.35 to below 0.55, and 0.55 or higher. Use gray for missing
> scores and list other-party counts separately.
>
> Start with the full Congress seated in 1980 and end with the latest Congress in the files. Exclude House delegates,
> retain midterm replacements and separate party records for switchers, and explain that the curves connect aggregate
> counts rather than individual members. Accept both CSV paths, an optional output path, and an optional start year as
> command-line arguments. Include a usage example.

## Data Source

The data for `Hall_members.csv` and `Sall_members.csv` can be downloaded from
Voteview (https://voteview.com/).
