This is an R package to create mapping functions using the mapgl package by Kyle Walker on data from the gRs package, made by me.

The goal is to have an easy to use package / functions that tie directly to the gRs package and allow for the quick mapping of environmental data.

Posit package manager skills and tidy data skills should be employed at all times.

Use the tidyverse at all times

Use posit-dev skills at all times

Don't over comment on code. Keep comments simple and concise.

Functions should be consistent in structue and naming, wherever possible, with gRs and other packages of mine (AEQuIS, esdatr, DPE etc.)

Functions should be layerable, so a basic function call can be added to or modified with additional mapgl calls.


Work on main, unless implementing a breaking change or doing experimental work in which case create a branch.
Don't commit anything unless specifically instructed.

ALWAYS review existing functions in dependant packages such as mapgl and gRs so the existing functions can be implemented before writing any custom code. Often functions already exist, particularly in mapgl.