-- Retail Transaction & Customer Analytics
-- BAIS 358 Data Modeling and Management, Assignment 6 Part 2
-- Portfolio adaptation of my submitted coursework.
-- Academic context: the instructor provided the dunnhumby schema/data and the business
-- questions. The SQL statements below are my query solutions; the instructor prompt is
-- intentionally omitted from this public portfolio copy.

-- Query solution 1
SELECT
    product.product_id,
    product.manufacturer,
    product.department,
    product.commodity_desc,
    product.sub_commodity_desc,
    COUNT(DISTINCT basket_id)            AS num_baskets,
    SUM(quantity)                        AS total_quantity,
    ROUND(SUM(sales_value), 2)           AS total_sales_value
FROM product
JOIN transaction_data
      ON product.product_id = transaction_data.product_id
WHERE product.manufacturer = 2
  AND quantity    <> 0
  AND sales_value <> 0
GROUP BY
    product.product_id,
    product.manufacturer,
    product.department,
    product.commodity_desc,
    product.sub_commodity_desc
ORDER BY
    total_quantity DESC;

-- Query solution 2
SELECT
    ROUND(AVG(basket_stats.unique_items), 2)   AS avg_unique_items_per_basket,
    ROUND(AVG(basket_stats.total_quantity), 2) AS avg_quantity_per_basket,
    ROUND(MAX(basket_stats.basket_value), 2)   AS max_basket_value,
    ROUND(MIN(basket_stats.basket_value), 2)   AS min_basket_value,
    COUNT(*)                                   AS total_baskets
FROM (
    SELECT
        basket_id,
        COUNT(DISTINCT product_id) AS unique_items,
        SUM(quantity)              AS total_quantity,
        SUM(sales_value)           AS basket_value
    FROM transaction_data
    WHERE quantity    <> 0
      AND sales_value <> 0
    GROUP BY basket_id
) AS basket_stats;

-- Query solution 3
SELECT
    campaign_desc.campaign,
    campaign_desc.description,
    coupons_used_per_campaign.coupons_used,
    households_per_campaign.num_households * coupons_per_campaign.num_coupons AS coupons_created,
    ROUND(
        coupons_used_per_campaign.coupons_used
        / (households_per_campaign.num_households * coupons_per_campaign.num_coupons),
        4
    ) AS utilization_rate
FROM (
    -- coupons actually redeemed
    SELECT
        campaign,
        COUNT(*) AS coupons_used
    FROM coupon_redempt
    GROUP BY campaign
) AS coupons_used_per_campaign
JOIN (
    -- number of households in each campaign
    SELECT
        campaign,
        COUNT(DISTINCT household_key) AS num_households
    FROM campaign_table
    GROUP BY campaign
) AS households_per_campaign
    ON coupons_used_per_campaign.campaign = households_per_campaign.campaign
JOIN (
    -- number of distinct coupons in each campaign
    SELECT
        campaign,
        COUNT(DISTINCT coupon_upc) AS num_coupons
    FROM coupon
    GROUP BY campaign
) AS coupons_per_campaign
    ON coupons_used_per_campaign.campaign = coupons_per_campaign.campaign
JOIN campaign_desc
    ON campaign_desc.campaign = coupons_used_per_campaign.campaign
ORDER BY
    utilization_rate DESC;

-- Query solution 4
SELECT
    hh_demographic.household_size_desc,
    COUNT(DISTINCT hh_demographic.household_key) AS num_households,
    ROUND(SUM(transaction_data.sales_value), 2)  AS total_spend,
    ROUND(
        SUM(transaction_data.sales_value)
        / COUNT(DISTINCT hh_demographic.household_key),
        2
    ) AS avg_spend_per_household
FROM hh_demographic
JOIN transaction_data
      ON hh_demographic.household_key = transaction_data.household_key
WHERE quantity    <> 0
  AND sales_value <> 0
GROUP BY hh_demographic.household_size_desc
ORDER BY hh_demographic.household_size_desc;

-- Query solution 5
SELECT
    'Used at least one coupon' AS coupon_usage_flag,
    COUNT(*) AS num_households,
    ROUND(
        100.0 * COUNT(*)
        / (SELECT COUNT(*) FROM hh_demographic),
        2
    ) AS pct_of_households
FROM hh_demographic
WHERE household_key IN (
    SELECT DISTINCT household_key
    FROM coupon_redempt
)

UNION ALL

SELECT
    'No coupons used' AS coupon_usage_flag,
    COUNT(*) AS num_households,
    ROUND(
        100.0 * COUNT(*)
        / (SELECT COUNT(*) FROM hh_demographic),
        2
    ) AS pct_of_households
FROM hh_demographic
WHERE household_key NOT IN (
    SELECT DISTINCT household_key
    FROM coupon_redempt
);

-- Query solution 6
SELECT
    hh_demographic.income_desc,
    COUNT(DISTINCT hh_demographic.household_key) AS num_households,
    COUNT(DISTINCT coupon_redempt.household_key) AS households_using_coupons,
    COUNT(coupon_redempt.coupon_upc)             AS total_coupons_redeemed,
    ROUND(
        COUNT(coupon_redempt.coupon_upc)
        / COUNT(DISTINCT hh_demographic.household_key),
        2
    ) AS avg_coupons_per_household
FROM hh_demographic
LEFT JOIN coupon_redempt
       ON hh_demographic.household_key = coupon_redempt.household_key
GROUP BY hh_demographic.income_desc
ORDER BY hh_demographic.income_desc;

