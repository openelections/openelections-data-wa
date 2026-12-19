[![Build Status](https://github.com/openelections/openelections-data-wa/actions/workflows/data_tests.yml/badge.svg?branch=master)](https://github.com/openelections/openelections-data-wa/actions/workflows/data_tests.yml?query=branch%3Amaster)

# openelections-data-wa

This data comes from a database dump of the database that drives the pre-2007 election results search at http://www.sos.wa.gov/elections/results\_search.aspx.

It was provided by email in a ZIP archive named 2014.04.07-Elections Dbase.zip

A representative of the Washington Office of the Secretary of State Elections Division provided this description:
 
> It looks like Results\_Candidate includes the total votes cast for that candidate in that election, while Results\_Vote breaks the votes out by individual county.
> 
> For a single-county contest (countywide or a district located entirely within a single county), the two tables would give the same numbers.  For a multi-county office (statewide or a district that crosses county lines), there will be several records in Results\_Vote for each record in Results\_Candidate, and the votes in Results\_Vote should sum to the total in Results\_Candidate.
> 
> Results\_VoteTotals gives the total number of votes cast for all the candidates listed (ignoring write-ins), for use in calculating the percentage vote for each candidate.

## Manual cleaning 

Some files needed adjustments in order to be parsed as delimited text and loaded into the temporary database.  In these cases, the uncleaned file is stored with the extension *orig.txt*.

### Results\_Office.txt

The encoding had to be converted from latin-1 to utf-8.

```
iconv -f iso-8859-1 -t utf-8 --output raw/Results_Office.txt raw/
Results_Office.orig.txt

```

Second, a few lines in Results\_Office.txt had an an incorrectly placed line break.

* Line 301 was appended to line 300
* Line 303 was appended to line 302
* Lines 339 and 340 were appended to line 338
* Lines 342 and 343 were appended to line 341
* Line 440 was appended to line 439
* Line 442 was appended to line 441
* Line 444 was appended to line 443
* Line 446 was appended to line 445
* Line 448 was appended to line 447
* Line 589 was appended to line 588

### Results\_Candidate.txt

* Line 15840 (record with CandidateID 15842) had an improperly quoted and delimited FirstName field.
* Line 16315 (record with CandidateID 16317) had an improperly quoted and delimited FirstName field.

### Results\_Election.txt

An updated file, sent to us on 2014-10-06, had the string "NULL" for the election type ID of two presidential primary elections. I replaced this with the ID value 2, to be consistent with the original file and the other records for presidential primary elections.

```
sed s/NULL/2/ raw/Results_Election.orig.txt > raw/Results_Election.txt
```

See https://github.com/openelections/openelections-data-wa/issues/2 for background on why we got an updated file.

## Processing

As the raw files appear to be a dump from a relational databse, I loaded the data into a SQLite database in order to denormalize it.

Running this command loads the data into the SQLite database ``openelexdata.db``:

```
./bin/processwa.py loaddata
```

To generate the CSVs, run the ``processwa.py createcsvs`` command:

```
./bin/processwa.py createcsvs
```

The data dump contains results for as far back as November 8, 1898.  However, in the interest of keeping this repository small, I have only created CSVs for elections starting in the year 2000.  To generate CSVs for all elections, use the ``--startyear`` option to the ``processwa.py createcsvs`` command:

```
./bin/processwa.py createcsvs --startyear 1898
```

## Fields

In general, I tried to keep the field names in the result CSVs consistent with the field namess in the data dump.  In the CSVs, however, the field names are all lowercase.

The result CSVs contain the following fields:

* firstname - The candidate's first name. This can also contain the middle name, initial or nickname of the candidate.
* lastname - The candidate's last name.
* ballotname - The candidate's full name as it appears on the ballot.
* partyname - The candidate's party.  In many cases these values appear to be codes or abbreviations and will likely need some research to interpret.
* partycode - The candidate's party code.  Like partyname, these values are difficult to interpret.
* officename - The name of the office for the election result.
* officeposition - The "position" of the office, often used to distinguish between judicial offices in the same district.  This field can also include specifications about ballot measures.
* measuretext - The text of a ballot measure.  This is empty for office results.
* reporting_level - Either "state" for contest-wide results or "county" for county-level results.
* jurisdiction - Either "Washington" for contest-wide results or the county name for county-level results.
* votes - Number of votes for the jurisdiction.  

## Results converted from SoS exports (2002 and later)

Election results from 2002 onward were converted from files downloaded from the Washington Secretary of State (raw files live in the [openelections-sources-wa](https://github.com/openelections/openelections-sources-wa) repo). Files are named by election date, e.g. `2012/20121106__wa__general__precinct.csv` or by county where the source was by county (e.g. `2006/20061107__wa__general__kittias__precinct.csv`).

County- and precinct-level results converted directly from the SoS exports (recent county/precinct files, e.g. `2020/20201103__wa__general__precinct.csv` and `2026/20261103__wa__general__precinct.csv`) carry these fields:

* county - County name, without the "County" suffix.
* precinct_code, precinct - Precinct ID and precinct name (identical in most SoS exports).
* office - Office or ballot measure name as reported by the county.
* district - Congressional or legislative district number when included in the office name; otherwise blank.
* party - Party label as reported ("(Prefers ...)" in recent years; codes in older files).
* candidate - Candidate or choice name; includes summary choices: `Ballots Cast`, `Over Votes`, `Under Votes`, and (in some counties) `Registered Voters`.
* votes - Number of votes for the choice. A blank cell in recent SoS exports means the value was not reported (not zero); as a result, some precinct-level sums fall slightly short of county totals.

## Data quality

The automated [data tests](https://github.com/openelections/data-tests) run on every push (see badge above): duplicate entries, missing values in the required county/precinct/office columns, file format, and vote breakdown totals. All four suites pass as of December 2026.

Recent cleanups, each verified against the raw SoS sources in openelections-sources-wa:

* 2019, 2014: removed 20,898 exact-duplicate rows from the 2019 general and 2014 general/primary precinct files.
* 2012: disambiguated contests collapsed by the original conversion pipeline (King/Snohomish CD1 full-term vs. 1-month short-term races, Superior Court Judge positions in 8 counties, Douglas SJR 8221 vs. SJR 8223, Cowlitz presidential write-in names and LD19 Position 2 rows, Mason/Okanogan PUD districts, and 73 phantom Grays Harbor write-in rows).
* 2006: disambiguated 12 precinct names shared by distinct physical precincts (renamed using the SoS precinct IDs, e.g. the three "W Clarkston 1" precincts are now IDs 501/502/503), and dropped 30 all-blank King rows.
* 2010: restored lost party/candidate/district labels on six Pierce County US House rows (Tacoma precincts 27304-27306).
* 2004 Clark: restored 124 lost precinct names on the LD17 Position 2 rows (Wallace, Rhine), recovered from the identical precinct sequence of the Position 1 (Dunn) block.
* 2000-2006: filled the office column on 1,924 per-precinct Registration/Ballots rows, dropped 316 county/district subtotal rows with an empty precinct, and restored the missing county name on 173 Clark total rows.
* 2026: county- and precinct-level results converted from the November 3, 2026 general election exports, with consecutive-whitespace artifacts cleaned.

Known source-data quirks (not fixable at precinct level): the 2026 SoS precinct leaves ~10,400 cells unreported (blank, not zero) so precinct sums fall slightly short of county totals; the 2004 Chelan Condotta (LD12-1) county total row contradicts its per-precinct sums; and 2004 Ferry/Kittias totals exceed per-precinct sums by a few votes.
