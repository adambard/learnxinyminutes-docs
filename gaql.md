---
name: GAQL
filename: learngaql.sql
contributors:
    - ["Augusta Bhardwaj", "https://meetadmiral.com"]
---

GAQL (Google Ads Query Language) is the read-only query language of the Google
Ads API. It looks like SQL, but there are no joins, no `GROUP BY`, no `OR` and
no arithmetic. You name fields, and the API decides how rows are joined and how
metrics are split.

You send a query as a string to `GoogleAdsService.SearchStream` (or `Search`,
which returns pages), or paste it into the [query validator][1].

Send one query at a time, with no semicolon at the end. Comments that start
with `--` or `#` work, although the published grammar does not mention them.
`/* */` does not. Queries marked "Error" below are refused by the API.

```sql
-----------------------------------------------------------
-- 1. The shape of a query
-----------------------------------------------------------

-- Clauses always come in this order. Only SELECT and FROM are required.
SELECT campaign.id, campaign.name, metrics.clicks
FROM campaign
WHERE campaign.status = 'ENABLED'
ORDER BY metrics.clicks DESC
LIMIT 10
PARAMETERS include_drafts = true

-- Keywords ignore case. Field names and enum values do not.
select campaign.id from campaign where campaign.status = 'PAUSED'

-- Error: enum values are upper case.
SELECT campaign.id FROM campaign WHERE campaign.status = 'paused'

-- Error: there is no star. Every field is named.
SELECT * FROM campaign

-----------------------------------------------------------
-- 2. The four kinds of field
-----------------------------------------------------------

-- campaign.name     an attribute of the resource in FROM
-- customer.id       an attribute of a parent resource
-- segments.device   splits the metrics into more rows
-- metrics.clicks    a number
SELECT campaign.name, customer.id, segments.device, metrics.clicks
FROM campaign

-- FROM takes one resource. Its parents, and a few others such as the budget,
-- are joined for you.
SELECT ad_group.name, campaign.name, campaign.status
FROM ad_group

SELECT campaign.name, campaign_budget.amount_micros
FROM campaign

-- Error: the join only goes up. A campaign cannot read its ad groups.
SELECT campaign.name, ad_group.name
FROM campaign

-- Many reports are resources of their own, with names ending in _view.
SELECT search_term_view.search_term, metrics.clicks
FROM search_term_view
WHERE segments.date DURING LAST_30_DAYS

-----------------------------------------------------------
-- 3. Money
-----------------------------------------------------------

-- Money is an integer in micros: 1500000 means 1.50 in the account's currency.
-- GAQL cannot divide, so convert it in your own code.
SELECT customer.currency_code, metrics.cost_micros, metrics.average_cpc
FROM customer
WHERE segments.date DURING LAST_7_DAYS

-- Compare against micros too. This is "spent more than 20".
SELECT campaign.name, metrics.cost_micros
FROM campaign
WHERE metrics.cost_micros > 20000000
  AND segments.date DURING LAST_30_DAYS

-----------------------------------------------------------
-- 4. WHERE
-----------------------------------------------------------

-- Conditions are joined with AND only.
SELECT campaign.name
FROM campaign
WHERE campaign.status != 'REMOVED'
  AND campaign.advertising_channel_type IN ('SEARCH', 'SHOPPING')

-- Error: OR does not exist. Use IN, or run two queries.
SELECT campaign.name
FROM campaign
WHERE campaign.status = 'ENABLED' OR campaign.status = 'PAUSED'

-- = is case sensitive. LIKE is not. In LIKE, % is any text and _ is any one
-- character.
SELECT campaign.name
FROM campaign
WHERE campaign.name LIKE '%brand%'

-- Put %, _, [ or ] in square brackets to match the character itself. This
-- finds names that end in _2026.
SELECT campaign.name
FROM campaign
WHERE campaign.name LIKE '%[_]2026'

-- REGEXP_MATCH uses RE2, must match the whole value, and is case sensitive
-- unless you add (?i).
SELECT campaign.name
FROM campaign
WHERE campaign.name REGEXP_MATCH '(?i).*(brand|generic).*'

-- Lists have their own operators: CONTAINS ANY, CONTAINS ALL, CONTAINS NONE.
SELECT ad_group_ad.ad.id
FROM ad_group_ad
WHERE ad_group_ad.ad.final_urls CONTAINS ANY ('https://example.com/')

-- IS NULL and IS NOT NULL
SELECT campaign.name
FROM campaign
WHERE campaign.bidding_strategy IS NULL

-----------------------------------------------------------
-- 5. Dates
-----------------------------------------------------------

-- Dates follow the account's time zone, not UTC and not yours.
-- DURING takes a named range. Ranges such as LAST_7_DAYS leave out today.
SELECT campaign.name, metrics.clicks
FROM campaign
WHERE segments.date DURING LAST_7_DAYS

-- Any other range uses BETWEEN, which includes both ends.
SELECT campaign.name, metrics.clicks
FROM campaign
WHERE segments.date BETWEEN '2026-01-01' AND '2026-01-31'

-- Error: not every number of days has a name.
SELECT campaign.name FROM campaign WHERE segments.date DURING LAST_90_DAYS

-- A week, month or quarter is named by its first day.
SELECT campaign.name, segments.month, metrics.clicks
FROM campaign
WHERE segments.month = '2026-05-01'

-- Error: weeks start on Monday, and this is a Tuesday.
SELECT campaign.name, segments.week, metrics.clicks
FROM campaign
WHERE segments.week = '2026-05-05'

-----------------------------------------------------------
-- 6. Segments, where most mistakes happen
-----------------------------------------------------------

-- One row per campaign, with the 30 days added up.
SELECT campaign.name, metrics.clicks
FROM campaign
WHERE segments.date DURING LAST_30_DAYS

-- One row per campaign per day. Selecting a segment is the GROUP BY.
SELECT campaign.name, segments.date, metrics.clicks
FROM campaign
WHERE segments.date DURING LAST_30_DAYS

-- Error: a selected date needs a date range in WHERE.
SELECT campaign.name, segments.date, metrics.clicks
FROM campaign

-- Error: a segment used in WHERE must also be selected. Only date, week,
-- month, quarter and year are excused.
SELECT campaign.name, metrics.clicks
FROM campaign
WHERE segments.device = 'MOBILE'

-- A segmented query drops every row whose metrics are all zero. This returns
-- only the campaigns that had impressions:
SELECT campaign.name, segments.device, metrics.impressions
FROM campaign
WHERE segments.date DURING LAST_30_DAYS

-- To list every campaign, leave segments out of SELECT:
SELECT campaign.name, metrics.impressions
FROM campaign
WHERE segments.date DURING LAST_30_DAYS

-----------------------------------------------------------
-- 7. ORDER BY, LIMIT and PARAMETERS
-----------------------------------------------------------

-- Without ORDER BY the order of rows is not defined.
SELECT campaign.name, metrics.impressions, metrics.clicks
FROM campaign
WHERE segments.date DURING LAST_30_DAYS
ORDER BY metrics.impressions DESC, campaign.name
LIMIT 5

-- Error: a metric must be selected before you can sort by it.
SELECT campaign.name
FROM campaign
ORDER BY metrics.clicks DESC

-- Each row also carries resource_name, the ID you need to change an object.
-- Leave it out when you only want a report.
SELECT campaign.name
FROM campaign
PARAMETERS omit_unselected_resource_names = true

-----------------------------------------------------------
-- 8. Asking the API about its own fields
-----------------------------------------------------------

-- A second service, GoogleAdsFieldService, takes GAQL with no FROM. It tells
-- you which fields you may select, filter by or sort by.
SELECT name, category, data_type, selectable, filterable, sortable
WHERE name = 'metrics.cost_micros'

-- Which fields go with a resource? Read selectable_with.
SELECT name, selectable_with
WHERE name = 'campaign'
```

## Further reading

* [The GAQL grammar, on one page][2]
* [Query cookbook, with a query for each screen of Google Ads][3]
* [Interactive query builder][4]

[1]: https://developers.google.com/google-ads/api/fields/latest/query_validator
[2]: https://developers.google.com/google-ads/api/docs/query/grammar
[3]: https://developers.google.com/google-ads/api/docs/query/cookbook
[4]: https://developers.google.com/google-ads/api/fields/latest/overview_query_builder
