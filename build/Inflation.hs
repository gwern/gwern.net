{-# LANGUAGE OverloadedStrings #-}
module Inflation (nominalToRealInflationAdjuster, nominalToRealInflationAdjusterHTML, inflationDollarTestSuite, testInflation, isInflationURL, isInflationLink) where

-- InflationAdjuster
-- Author: gwern
-- Date: 2019-04-27
-- When:  Time-stamp: "2026-04-27 12:35:02 gwern"
-- License: CC-0
--
-- Experimental Pandoc module for fighting <https://en.wikipedia.org/wiki/Money_illusion> by
-- implementing automatic inflation adjustment of nominal date-stamped dollar or Bitcoin amounts to
-- provide real prices; Bitcoin's exchange rate has moved by multiple orders of magnitude over its
-- early years (rendering nominal amounts deeply unintuitive), and this is particularly critical in
-- any economics or technology discussion where $1 in 1950 corresponds to about $8.24 in 2019
-- under this series. (Misunderstanding of inflation may be getting worse over time:
-- <https://papers.ssrn.com/sol3/papers.cfm?abstract_id=3469008> )
--
-- Prior typographic art: minimal. Most nominal amounts are never inflation-adjusted, and where they are, the author
-- usually settles for either replacing the number, using an ad hoc currency unit like '$2012', or
-- verbosely putting it in parentheses, like '$10 ($100 in 2019)'.
-- (My approach may have been inspired by the 2008 Wikipedia template: <https://en.wikipedia.org/wiki/Template:Inflation>.)
--
-- Years/dates are specified in a variant of my interwiki link syntax (see Interwiki.hs); for example: '[$50]($2000)'
-- or '[₿0.5](₿2017-01-01)'.
-- As a backup syntax (eg. for use inside link anchor texts), one can write it as a span
-- like '[$50]{inflation=$2000}' (ie. `<span data-inflation="$2000">$50</span>`).
-- Dollar amounts use year, and Bitcoins use full dates, as the greater
-- temporal resolution is necessary. Price indices and exchange rates are specified in Config.Inflation
-- and need to be manually updated every once in a while; if out of date, the last available rate is
-- carried forward for future adjustments.
-- Note that in the interests of simplicity and predictability, we do *not* attempt to parse and adjust more complicated number statements like ranges; a link like '[$1-$10]($2000)' or '[$1–10]($2000)' will throw a fatal error. This must be written with separate amounts, like '[$1]($2000)–[$10]($2000)'. (We require a currency symbol, even if arguably redundant with the link, for explicitness and to ensure an inflation-adjustment really is desired, since it is unavoidably visually obtrusive.)
--
-- Dollar-years may range 1913–∞, although future years may be meaningless.
-- Dollars are inflation-adjusted using the CPI from 1913 to 1958, then the Personal Consumption
-- Expenditures (PCE) Index thereafter, which is recommended by the Federal Reserve and others as
-- more accurately reflecting consumer behavior & welfare than the CPI.
--
-- Bitcoins are exchange-rate-adjusted using a mix of Pizza Day, historical exchange rates, and
-- Poloniex daily dumps, and their dollar-equivalent inflation-adjusted to the current year. Rates
-- are linearly interpolated for missing in-between dates, and carried forwards/backwards when
-- outside of the provided dataset of daily exchange rates.
--
-- For discussion of other possible ways to adjust currency amounts or stocks, see <https://gwern.net/subscript#inflation>.

-- Examples: '[$50.50]($1970)', '[₿50.50](₿2017-01-01)', or
-- '[$100]{inflation=$2024}' inside an existing link.

import Control.Monad (unless)
import Data.Array ((!), bounds)
import Data.Maybe (fromMaybe, isNothing)
import Data.Time (Day, defaultTimeLocale, diffDays, parseTimeM, toGregorian)
import Text.Pandoc (nullAttr, Inline(Link, Span, Str, Subscript, Superscript))
import qualified Data.Map.Strict as M (fromList, lookupGE, lookupLE, Map)
import qualified Data.Text as T (concat, filter, head, init, isInfixOf, isPrefixOf, last, length, take, unpack, tail, Text, replace)

import qualified Config.Misc as CM (currentYear)
import Metadata.Format (printDouble)
import Metadata.Date (isDate)
import Utils (isFinite, readMaybeT, errorT, inlinesToText, replaceCheckedT, sed, toHTML, delete, isInflationURL, isInflationLink, tshow)
import qualified Config.Inflation as C (validPrice, cpiLevels, pceLevels, bitcoinUSDExchangeRateHistory, minRelativeChange, inflationDollarLinkTestCases)

-- ad hoc dollar-only string-munging version of `nominalToRealInflationAdjuster`, which attempts to parse out an amount and adjust it to a specified date.
-- Intended for use with titles of annotations where dates are available.
-- WARNING: must be used *after* `typesetHtmlField`  / `titlecase'`, as they may break the inline HTML <span>s.
nominalToRealInflationAdjusterHTML :: T.Text -> T.Text -> T.Text
nominalToRealInflationAdjusterHTML _ "" = ""
nominalToRealInflationAdjusterHTML "" s = s
nominalToRealInflationAdjusterHTML date s
  | not ("$" `T.isInfixOf` s) = s -- no possible amount to adjust
  | "<span data-inflation=\"" `T.isInfixOf` s || "<span class=\"inflation-adjusted\"" `T.isInfixOf` s = s -- already adjusted
  -- invalid date to adjust to; NOTE: in theory, this is only called in LinkMetadata.hs & every date read from GTX should have passed `isDate` validation already, and the date is always valid; but we double-check anyway (might be interactive input or something)
  | not (isDate date) = errorT ("nominalToRealInflationAdjusterHTML: passed a malformed date? " <> date <> "; s: " <> s)
  -- All OK; start adjusting:
  | otherwise =
               let year = "$" <> T.take 4 date
                   amount = sed "^(.*),$" "\\1" $ -- delete trailing commas which are not part of the number: eg. 'For $1, you can buy it now!'
                            sed "^.*(\\$[1-9][0-9,.]*).*$" "\\1" s
                   inflated = nominalToRealInflationAdjuster $ Link nullAttr [Str amount] (year, "")
                   inflatedString = Utils.toHTML inflated
               in if not ("$" `T.isPrefixOf` amount) -- the regexp did not match, so `amount` is the whole string: a '$' without an amount, eg. TeX math like '$\\frac{x}{y}$'
                  then s else
                  if amount == inflatedString then s else replaceCheckedT amount inflatedString s -- NOTE: `replace`/`replaceChecked` requires the arguments to be different to avoid bugs, so we must guarantee that we do not attempt to run an identity transform; and we ensure that the replacement happened.

nominalToRealInflationAdjuster :: Inline -> Inline
nominalToRealInflationAdjuster x@(Span (a, b, [(k, v)]) inlines) = if  k /= "inflation" then x
                                                                     else nominalToRealInflationAdjuster (Link (a,b,[]) inlines (v,""))
nominalToRealInflationAdjuster x@(Link _ _ ("", _)) = error $ "Inflation adjustment (Inflation.hs: nominalToRealInflationAdjuster) failed on malformed link: " ++ show x
nominalToRealInflationAdjuster x@(Link _ _ (ts, _))
  | t == '$'     = dollarAdjuster CM.currentYear x
  | t == '\8383' = bitcoinAdjuster CM.currentYear x --- official Bitcoin Unicode: '₿'/'\8383'; obsoletes THAI BAHT SIGN
  where t = T.head ts
nominalToRealInflationAdjuster x = x

-- hardwired for 2023 results.
inflationDollarTestSuite :: [((T.Text, -- test-case: Amount
                               T.Text), -- test-case: Original Year
                               Inline, -- Expected result
                               Inline)] -- Actual result (which ≠ Expected)
inflationDollarTestSuite = filter (\(_,expect,result) -> expect/=result) $ map (\((t,y), expected) -> ((t,y), expected, dollarAdjuster 2023 (Link ("",[],[]) [Str t] (y, "")))) C.inflationDollarLinkTestCases

-- Run through Test.testAll; the independent ratios are published price levels.
testInflation :: IO ()
testInflation = do
  unless (null inflationDollarTestSuite) $ error $ "Dollar rendering: " ++ show inflationDollarTestSuite
  mapM_ check
    [ ("CPI", inflationAdjustUSD 100 1913 1958, 100 * 28.858 / 9.883)
    , ("CPI/PCE splice", inflationAdjustUSD 100 1958 1959, 100 * 15.290 / 15.066)
    , ("PCE", inflationAdjustUSD 100 1960 2023, 100 * 120.505 / 15.541)
    , ("same year", inflationAdjustUSD 100 2022 2022, 100)
    , ("backwards", inflationAdjustUSD 100 2023 2022, 100 * 116.038 / 120.505)
    , ("before series", inflationAdjustUSD 100 1900 2023, 100)
    , ("project last change", inflationAdjustUSD 100 latest (latest+2), 100 * lastRatio * lastRatio)
    , ("non-midpoint missing bitcoin quote", nominalBitcoinQuote bitcoinQuotes (bitcoinDay "2015-01-08"), 296 + (219-296)/6)
    , ("bitcoin interpolation crosses year", quote "2021-01-01", 120)
    , ("bitcoin lower bound", quote "2019-01-01", 100)
    , ("bitcoin upper bound", quote "2022-01-01", 130)
    , ("bitcoin exact quote", quote "2021-01-02", 130)
    ]
  -- Large downward adjustments also matter. The Depression-era drop is
  -- observed historical CPI; the reverse comparison uses actual PCE levels.
  let renderUSD fromYear toYear = dollarAdjuster toYear (Link nullAttr [Str "$100"] (fromYear, ""))
      displayed fromYear toYear = case renderUSD fromYear toYear of
        Span (_, _, attrs) _ -> lookup "amount-current" attrs
        _ -> Nothing
  unless (displayed "$1929" 1933 == Just "75.38" &&
          displayed "$2023" 1960 == Just "12.9" &&
          isNothing (displayed "$2023" 2022)) $
    error "Inflation: large decreases must be displayed and small decreases suppressed"
  let math = "Pro Tip: Get Expressions like <span class=\"math inline\">$\\frac{\\Xi}{\\overline{\\Xi}}$</span>."
  unless (nominalToRealInflationAdjusterHTML "2021-06-04" math == math) $
    error "Inflation: a title with a dollar sign but no amount (TeX math) must be left alone"
  -- ₿10,000 × $0.003 × (120.505 / 90.514) = $39.94 in 2023 dollars.
  let rendered = bitcoinAdjuster 2023 (Link nullAttr [Str "₿10,000"] ("₿2010-05-22", ""))
  case rendered of
    Span (_, ["inflation-adjusted"], attrs) [Str "$39.94", _]
      | lookup "amount-current" attrs == Just "39.94" && lookup "year-current" attrs == Just "2023" -> return ()
    _ -> error $ "Bitcoin rendering: " ++ show rendered
  where quote = nominalBitcoinQuote (M.fromList [(bitcoinDay "2020-12-30", 100), (bitcoinDay "2021-01-02", 130)]) . bitcoinDay
        latest = snd (bounds C.pceLevels)
        lastRatio = C.pceLevels ! latest / C.pceLevels ! (latest-1)
        check (name, actual, expected) = unless (abs (actual - expected) < 1e-8) $
          error $ "Inflation: " ++ name ++ ": got " ++ show actual ++ ", expected " ++ show expected

finiteAmount :: String -> Double -> Double
finiteAmount context x
  | isFinite x = x
  | otherwise = error $ "Inflation: non-finite " ++ context ++ " " ++ show x

dollarAdjuster :: Int -> Inline -> Inline
dollarAdjuster _ l@(Link _ _ ("", _)) = error $ "Inflation.hs: dollarAdjuster: Inflation adjustment failed on malformed link (no old-date specified): " ++ show l
dollarAdjuster currentyear l@(Link _ text (oldYears, _))
  | not ("$" `T.isPrefixOf` text') = error $ "Inflation.hs: dollarAdjuster: amount text must begin with a dollar sign: " ++ show l
  -- if the adjustment is <X%, don't bother, it's not misleading enough yet to need adjusting:
  | oldDollar == 0 || abs (adjustedDollar - oldDollar) < C.minRelativeChange * abs oldDollar
  = Span nullAttr text -- just strip out the inflation annotation & do nothing
  | otherwise
   =    Span ("", -- no unique identifier available
              ["inflation-adjusted"], -- CSS/HTML class for styling
              -- provide all 4 variables as metadata the <span> tags for possible CSS/JS processing
              [("year-original",oldYear),("amount-original",oldDollarString),
               ("year-current",tshow currentyear),("amount-current",adjustedDollarString),
               ("title", T.concat ["Inflation-adjusted US dollar: from nominal $", oldDollarString', " in ", oldYear, " → real $", adjustedDollarString, " in ", tshow currentyear]) ])
        -- [Str ("$" ++ oldDollarString), Subscript [Str oldYear, Superscript [Str ("$"++adjustedDollarString)]]]
        [Str ("$" <> adjustedDollarString),  Span ("",["subsup"],[]) [Superscript [Str $ "$" <> oldDollarString'], Subscript [Str oldYear]]]
    where text' = delete " " $ T.replace " " "," $ inlinesToText text
          -- oldYear = '$1970' → '1970'
          oldYear = if T.length oldYears /= 5 || T.head oldYears /= '$' then error (show l) else T.tail oldYears
          -- '$50.50' → '50.50'; '$50.50k' → '50500.0'; '$50.50m' → 5.05e7; '$50.50b' → 5.05e10; '$50.50t' → 5.05e13
          oldDollarString = multiplyByUnits l $ T.filter (/= '$') text'
          oldDollar = case (readMaybeT (T.filter (/=',') oldDollarString) :: Maybe Double) of { Just d -> finiteAmount "dollar amount" d; Nothing -> errorT ("Inflation: oldDollar: " <> tshow l <> ":" <> oldDollarString) }
          oldDollarString' = printDouble 2 oldDollar
          adjustedDollar = dollarAdjust currentyear oldDollar oldYear
          adjustedDollarString = printDouble 2 adjustedDollar
dollarAdjuster _ x = x

multiplyByUnits :: Inline -> T.Text -> T.Text
multiplyByUnits l "" = error $ "Inflation.hs (dollarAdjuster): an empty amount was processed from 'text' variable. Original input: " ++ show l
multiplyByUnits l amount = let (unit, rest) = (T.last amount, fromMaybe (errorT ("Inflation.multiplyByUnits: not a number: " <> amount)) (readMaybeT (T.init $ T.filter (/=',') amount)) :: Double) in -- eg. '100m' → ('m',"100")
                           if unit `elem` ("0123456789"::String) then amount else tshow $ finiteAmount "scaled amount" $ case unit of
                                                                              'k' -> rest*1000
                                                                              'm' -> rest*1000000
                                                                              'b' -> rest*1000000000
                                                                              't' -> rest*1000000000000
                                                                              e -> error $ "Inflation.hs (dollarAdjuster:multiplyByUnits): a malformed unit multiplier appeared in 'text' variable. Attempted unit multiplication by '" ++ show e ++ "'; original: " ++ show l

dollarAdjust :: Int -> Double -> T.Text -> Double
dollarAdjust cy amount year = case (readMaybeT year :: Maybe Int) of
                                Just oldYear -> inflationAdjustUSD amount oldYear cy
                                Nothing -> errorT (tshow amount <> " " <> year)

-- Price levels are on the PCE scale. Ratios count each intervening year once,
-- support reverse conversion, and project the last observed annual change.
priceLevel :: Int -> Double
priceLevel year
  | year < splice = (C.cpiLevels ! year / C.cpiLevels ! splice) * (C.pceLevels ! splice)
  | year <= latest = C.pceLevels ! year
  | otherwise = (C.pceLevels ! latest) * (C.pceLevels ! latest / C.pceLevels ! (latest - 1)) ^ (year - latest)
  where (splice, latest) = bounds C.pceLevels

inflationAdjustUSD :: Double -> Int -> Int -> Double
inflationAdjustUSD amount fromYear toYear
  | fromYear == toYear || min fromYear toYear < fst (bounds C.cpiLevels) = amount
  | otherwise = finiteAmount "adjusted dollars" $ amount * (priceLevel toYear / priceLevel fromYear)

bitcoinAdjuster :: Int -> Inline -> Inline
bitcoinAdjuster _ l@(Link _ _ ("", _)) = error $ "Inflation adjustment (bitcoinAdjuster) failed on malformed link: " ++ show l
bitcoinAdjuster currentyear l@(Link _ text (oldDates, _)) =
   Span ("",
            ["inflation-adjusted"],
            [("year-original",oldDate),         ("amount-original",oldBitcoinString),
             ("year-current",tshow currentyear), ("amount-current", adjustedBitcoinString),
             ("title", T.concat ["Bitcoin converted to US dollars: ₿", oldBitcoinString, " on ", oldDate, " → $", adjustedBitcoinString, " in ", tshow currentyear]) ])
      [Str ("$" <> adjustedBitcoinString),  Span ("",["subsup"],[]) [Superscript text, Subscript [Str oldYear]]]
  where oldDate = if T.length oldDates /= 11 || T.head oldDates /= '\8383' then error (show l) else T.tail oldDates
        oldBitcoinString = T.filter (/= '\8383') $ inlinesToText text
        oldBitcoin = case (readMaybeT (T.filter (/=',') oldBitcoinString) :: Maybe Double) of
                       Just ob -> finiteAmount "bitcoin amount" ob
                       Nothing -> error $ "Inflation.bitcoinAdjuster: 'oldBitcoin' failed at reading 'oldBitcoingString' into a double; 'oldBitcoinString' was: " ++ show oldBitcoinString ++ "; Inline input was: " ++ show l
        oldYear = T.take 4 oldDate -- it takes up too much space to display full dates like '2017-01-01'; readers only really need the year; the exact date is provided in the tooltip
        date = bitcoinDay (T.unpack oldDate) -- OK: `parseTimeM` & the exchange-rate table are `String`
        (year, _, _) = toGregorian date
        nominalUSD = finiteAmount "nominal dollars" $ oldBitcoin * nominalBitcoinQuote bitcoinQuotes date
        adjustedBitcoinString = printDouble 2 (inflationAdjustUSD nominalUSD (fromInteger year) currentyear)
bitcoinAdjuster _ x = x

-- Quotes are nominal dollars per bitcoin. Interpolate or carry the nominal
-- quote first, then convert dollars of the requested year to the display year.
bitcoinQuotes :: M.Map Day Double
bitcoinQuotes = M.fromList [(bitcoinDay date, checked date quote) | (date, quote) <- C.bitcoinUSDExchangeRateHistory]
 where
  checked date x | C.validPrice x = x
                 | otherwise = error $ "Invalid bitcoin quote for " ++ date

bitcoinDay :: String -> Day -- NOTE: `String`: `parseTimeM` & the exchange-rate table are `String`
bitcoinDay date = case parseTimeM False defaultTimeLocale "%F" date of
  Just day | show day == date -> day
  _ -> error $ "Inflation: expected a valid YYYY-MM-DD bitcoin date, got " ++ show date

nominalBitcoinQuote :: M.Map Day Double -> Day -> Double
nominalBitcoinQuote quotes date = case (M.lookupLE date quotes, M.lookupGE date quotes) of
  (Just (before, lo), Just (after, hi))
    | before == after -> lo
    | otherwise -> lo + (hi - lo) * fromInteger (diffDays date before) / fromInteger (diffDays after before)
  (Just (_, lo), Nothing) -> lo
  (Nothing, Just (_, hi)) -> hi
  (Nothing, Nothing) -> error "Inflation: empty bitcoin quote table"
