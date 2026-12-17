## Resubmission

This is a resubmission. In this version I have:

* removed the link to the Bangla Wikipedia main page (https://bn.wikipedia.org)
  from the help page of bd_districts; it redirected (status 301) and was
  reported by the incoming pre-tests. The source is now named in plain text.

The other parts of the pre-test NOTE are "New submission" and the words
explained below (thana, upazila, lakh, crore, Bangla), which are spelled
correctly.

## R CMD check results

0 errors | 0 warnings | 0 notes

* This is a new release.
* On some platforms R CMD check may give a NOTE about marked UTF-8 strings
  in the data. The data sets contain the official Bangla (Bengali-script)
  names of the districts and divisions of Bangladesh, stored as UTF-8; they
  are an intended part of the data.
* Words in the DESCRIPTION that a spell check may flag are correct:
  "thana" and "upazila" are Bangladeshi administrative units, "lakh" and
  "crore" are Bangladeshi number units (100,000 and 10,000,000), and
  "Bangla" is the Bengali language.

## Test environments

* local Windows 11, R 4.6.1 (R CMD check --as-cran): Status OK
* local Linux, R 4.5.3 (R CMD check --as-cran): OK

## Data sources

The package includes reference data compiled from public sources (Bangladesh
Post office list, HDX/BBS administrative boundary names, ISO 3166-2:BD codes).
The sources are documented in inst/COPYRIGHTS and in the help pages of the
data sets.
