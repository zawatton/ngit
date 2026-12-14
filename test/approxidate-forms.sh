#!/bin/sh
# Compare approxidate token forms through Git and ngit log --since.
# Usage: TMPDIR=/outside/repository NGIT_NELISP=... sh test/approxidate-forms.sh
set -u
: "${TMPDIR:?set TMPDIR to a writable directory outside any repository}"
: "${NGIT_NELISP:?set NGIT_NELISP to the standalone NeLisp binary}"
root=$(cd "$(dirname "$0")/.." && pwd)
ulimit -v 8388608 || exit 1
sh "$root/tools/build-elc.sh" >/dev/null || exit 1
out=$(mktemp -d "$TMPDIR/ngit-approxidate-forms.XXXXXX") || exit 1
trap 'rm -rf "$out"' EXIT
export LC_ALL=C GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL="$out/global-config"
export HOME="$out/home" XDG_CONFIG_HOME="$out/xdg"
mkdir -p "$HOME" "$XDG_CONFIG_HOME" "$out/repo" || exit 1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.com
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.com
ngit="$root/bin/ngit"
git init -q -b main "$out/repo" && cd "$out/repo" || exit 1

# Hourly commits around each fixed clock make date boundaries visible.
for center in 1688246000 1705400000 1796000000; do
  delta=-24
  while [ "$delta" -le 24 ]; do
    stamp=$((center + delta * 3600))
    printf '%s\n' "$stamp" > item
    git add item || exit 1
    GIT_AUTHOR_DATE="$stamp +0000" GIT_COMMITTER_DATE="$stamp +0000" \
      git commit -qm "hour $stamp" || exit 1
    delta=$((delta + 1))
  done
done

cat > "$out/forms" <<'EOF'
now
yesterday
tomorrow
today
never
midnight
noon
tea
AM
PM
last
last week
last month
last year
one day ago
two weeks ago
three months ago
four years ago
five hours ago
six minutes ago
seven seconds ago
eight days
nine weeks
ten months
1 second ago
2 seconds ago
3 minutes ago
4 hours ago
5 days ago
6 weeks ago
7 months ago
8 years ago
1 day 2 hours ago
2 weeks 3 days ago
3 months 4 days ago
1 year 2 months ago
6pm yesterday
yesterday 6pm
noon yesterday
midnight yesterday
tea yesterday
3pm
10am
12am
12pm
23:59
0:00
12:34:56
today 3pm
1 day ago 3pm
last friday 10:00
2 monday
sunday
sunday ago
this is garbage
garbage words
foo ago
half an hour ago
99999999
100000000
1688000000
@1688000000
2023
2024
69
70
37
38
00
01
23
99
2023-07-04
2023-07-04 10:00
2023-07-04T10:00:00Z
2023-07-04T10:00:00+09:00
2023-07-04T10:00:00-0500
Tue, 04 Jul 2023 10:00:00 +0000
Tue, 04 Jul 2023 10:00:00 -0400
Tue, 04 Jul 2023 10:00:00 +0900
Dec 25 2022 10:00
Dec 25 2022 10:00 UTC
Dec 25 2022 10:00 GMT
2022-12-25 10:00:00 +0200
2022-12-25 10:00:00 -0500
2022-12-25 10:00:00 +09:00
2022/12/25
12/25/2022
25/12/2022
25.12.2022
2022.12.25
2022-25-12
31.01.
12/25
6/5
5/6
1/2
2/1
3/4
4/3
7/8
8/7
10/11
11/10
12/1
1/12
1.2
2.1
3.4
4.3
7.8
8.7
10.11
11.10
12.1
1.12
1.week.ago
2.weeks.ago
3.days.ago
4.hours.ago
5.minutes.ago
6.seconds.ago
7.months.ago
8.years.ago
1 sunday
2 monday
3 tuesday
4 wednesday
5 thursday
6 friday
7 saturday
last sunday
last monday
last tuesday
last wednesday
last thursday
last friday
last saturday
Monday 10:00
Tuesday noon
Wednesday midnight
Thursday tea
Friday 3pm
Saturday 10am
Sunday 12:00pm
January
February
March
April
May
June
July
August
September
October
November
December
Jan 31
Feb 28
Mar 1
Apr 30
May 5
Jun 15
Jul 4
Aug 8
Sep 9
Oct 10
Nov 11
Dec 25
31 Jan
28 Feb
1 Mar
30 Apr
5 May
15 Jun
4 Jul
8 Aug
9 Sep
10 Oct
11 Nov
25 Dec
1st of January
2nd of February
3rd of March
4th of April
5th of May
6th of June
7th of July
8th of August
9th of September
10th of October
11th of November
12th of December
1st January
2nd February
3rd March
4th April
5th May
6th June
7th July
8th August
9th September
10th October
11th November
12th December
Jan 1st
Feb 2nd
Mar 3rd
Apr 4th
May 5th
Jun 6th
Jul 7th
Aug 8th
Sep 9th
Oct 10th
Nov 11th
Dec 12th
January 1 00
February 2 01
March 3 23
April 4 37
May 5 38
June 6 69
July 7 70
August 8 71
September 9 99
October 10 2023
November 11 2024
December 12 2025
1 Jan 00
2 Feb 01
3 Mar 23
4 Apr 37
5 May 38
6 Jun 69
7 Jul 70
8 Aug 71
9 Sep 99
10 Oct 2023
11 Nov 2024
12 Dec 2025
Jan 1 00:00
Feb 2 01:02
Mar 3 12:34
Apr 4 23:59
May 5 10:15
Jun 6 18:30
Jul 7 3pm
Aug 8 10am
Sep 9 noon
Oct 10 midnight
Nov 11 tea
Dec 12 2023 17:30
2023-01-02T03:04:05Z
2023-02-03T04:05:06+0100
2023-03-04T05:06:07-0230
2023-04-05T06:07:08+09:00
2023-05-06T07:08:09-08:00
2023-06-07T08:09:10 GMT
2023-07-08T09:10:11 UTC
2023-08-09T10:11:12 EST
2023-09-10T11:12:13 PST
2023-10-11T12:13:14 JST
not-a-date
no date here
alpha beta gamma
date words nonsense
0000 garbage
123456789 garbage
1 xyz ago
0 days ago
0003 days ago
00003 days ago
29.02.
30.02.
31.04.
13/40/2023
40/13/2023
2023/13/40
2023-02-29
2024-02-29
2/29/2024
29.02.2024
February 29 2024
Feb 29th 2024
29th of February 2024
April 31 2023
June 31 2023
September 31 2023
2023-01-01 00:00:00 +0000
2023-01-01 00:00:00 -1200
2023-01-01 00:00:00 +1400
2023-01-01 00:00:00 +05:45
2023-01-01 00:00:00 -0330
2023-01-01 00:00:00 +0000 trailing
Tue, 01 Jan 2023 00:00:00 +0000
Sun, 31 Dec 2023 23:59:59 -0500
Sat, 29 Feb 2020 12:34:56 +0900
Fri, 31 Apr 2021 10:20:30 GMT
1day ago
2days ago
3hour ago
4hours ago
5min ago
6minutes ago
7sec ago
8seconds ago
9week ago
10weeks ago
1month
2months
3year
4years
5mon
last day
last hour
last second
next week
next month
next year
this week
this month
this year
2 ago
2 days
3 weeks
4 months
5 years
one hour ago
two days ago
three weeks ago
four months ago
five years ago
ten seconds ago
March 15th
July 4th
4th of July
31st of January
22nd of November
21st of June
11th of August
12th of September
13th of October
20th of December
32nd of December
1.1.70
2.3.71
3.4.99
4.5.00
5.6.01
6.7.23
7.8.37
8.9.38
9.10.69
10.11.70
11.12.71
12.1.99
1/1/70
2/3/71
3/4/99
4/5/00
5/6/01
6/7/23
7/8/37
8/9/38
9/10/69
10/11/70
11/12/71
12/1/99
1.1.2023
2.3.2024
3.4.2025
4.5.2026
5.6.2022
6.7.2021
7.8.2020
8.9.2019
9.10.2018
10.11.2017
11.12.2016
12.1.2015
1/1/2023
2/3/2024
3/4/2025
4/5/2026
5/6/2022
6/7/2021
7/8/2020
8/9/2019
9/10/2018
10/11/2017
11/12/2016
12/1/2015
Jan 1 2023 10:00 EST
Feb 2 2024 12:30 PST
Mar 3 2025 23:59 GMT
Apr 4 2026 01:02 UTC
May 5 2022 03:04 JST
Jun 6 2021 05:06 +0900
Jul 7 2020 07:08 -0400
Aug 8 2019 09:10 +05:45
Sep 9 2018 11:12 Z
Oct 10 2017 13:14 -0330
Nov 11 2016 15:16 +14:00
Dec 12 2015 17:18 -12:00
1pm yesterday
2am yesterday
12pm yesterday
12am yesterday
5:30pm yesterday
17:45 yesterday
00:15 yesterday
23:59 yesterday
1pm tomorrow
noon tomorrow
midnight tomorrow
tea tomorrow
last sunday noon
2 friday tea
3 monday midnight
4 tuesday 3pm
5 wednesday 10am
6 thursday 12pm
7 saturday 6pm
eight days ago noon
two weeks ago 3pm
one month ago midnight
three years ago tea
last month noon
last year 10am
31.1.2023
1.31.2023
31/1/2023
1/31/2023
2023.1.31
2023/1/31
2023-1-31
2023-31-1
2023.31.1
2023/31/1
12.25.2023
25.12.2023
12/25/23
25/12/23
2023-12-25 12:00
2023/12/25 12:00
25.12.2023 12:00
12/25/2023 12:00
25 Dec 2023 12:00
Dec 25 2023 12:00
December 25, 2023 12:00
December 25 2023 12:00 UTC
25 December 2023 12:00 GMT
Mon, 25 Dec 2023 12:00:00 +0000
Mon, 25 Dec 2023 12:00:00 -0500
Mon, 25 Dec 2023 12:00:00 +0900
Fri, 25 Dec 2020 12:00:00 +0000
garbage 12/25 words
the 3rd day of July
the fifth day of June
one two three
twenty five days ago
12:30pm
12:30am
6:05 PM
6:05 AM
3.14
4-5
2023-01
20230101
20230704T120000
20230704T1200
20230704T12
20230101123456
20230101 12:34:56
2023-07-04T12:00:00.123Z
2023-07-04 12:00:00.123 +0000
20070606
1688246000 +0900
@0
false
never ever
fourth of July
July fourth
July 4th 2023
4th July 2023
4 July 2023
July 4, 2023
2023 July 4
June 2023
2023 June
12 25 2023
25 12 2023
12 25 23
25 12 23
2023.12.25T12:00
2023-12-25T12:00:00-05:00
2023-12-25T12:00:00+05:30
Thu, 02 Jan 2020 03:04:05 +0000
Mon, 02 Jan 2023 03:04:05 +0000
Tue, 02 Jan 2024 03:04:05 +0000
Wed, 02 Jan 2025 03:04:05 +0000
Thu, 02 Jan 2026 03:04:05 +0000
Fri, 02 Jan 2027 03:04:05 +0000
Sat, 02 Jan 2028 03:04:05 +0000
Sun, 02 Jan 2029 03:04:05 +0000
Mon, 02 Jan 2030 03:04:05 +0000
Tue, 02 Jan 2031 03:04:05 +0000
Wed, 02 Jan 2032 03:04:05 +0000
Thu, 02 Jan 2033 03:04:05 +0000
Fri, 02 Jan 2034 03:04:05 +0000
Sat, 02 Jan 2035 03:04:05 +0000
Sun, 02 Jan 2036 03:04:05 +0000
Mon, 02 Jan 2037 03:04:05 +0000
Tue, 02 Jan 2038 03:04:05 +0000
Wed, 02 Jan 2039 03:04:05 +0000
Thu, 02 Jan 2040 03:04:05 +0000
Friday 12:00
Saturday 23:59
Sunday midnight
Monday noon
Tuesday tea
Wednesday 5pm
Thursday 8am
last Wednesday
last Thursday
last Friday
last Saturday
last Sunday
last Monday
last Tuesday
EOF

# Exercise three zones and three distinct Git test-clock values.
pass=0 fail=0 cases=0
run_zone() {
  TZ=$1 GIT_TEST_DATE_NOW=$2
  export TZ GIT_TEST_DATE_NOW
  while IFS= read -r form; do
    [ -n "$form" ] || continue
    for option in --since; do
      git log "$option=$form" --format=%ct --all >"$out/git-out" 2>"$out/git-err"; gr=$?
      "$ngit" log "$option=$form" --format=%ct --all >"$out/ngit-out" 2>"$out/ngit-err"; nr=$?
      cases=$((cases + 1))
      if [ "$gr" -eq "$nr" ] && cmp -s "$out/git-out" "$out/ngit-out" && cmp -s "$out/git-err" "$out/ngit-err"; then
        pass=$((pass + 1))
      else
        fail=$((fail + 1))
        printf 'FAIL TZ=%s NOW=%s FORM=%s\n' "$TZ" "$GIT_TEST_DATE_NOW" "$form"
        diff -u "$out/git-out" "$out/ngit-out" | head -8 || :
        diff -u "$out/git-err" "$out/ngit-err" | head -8 || :
      fi
    done
  done < "$out/forms"
}
run_zone UTC 1688246000
run_zone America/New_York 1705400000
run_zone Asia/Tokyo 1796000000
printf 'approxidate-forms: %d cases, %d passed, %d failed\n' "$cases" "$pass" "$fail"
[ "$fail" -eq 0 ]
