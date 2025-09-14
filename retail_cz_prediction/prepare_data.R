suppressPackageStartupMessages({
    library(eurostat)
    library(dplyr)
    library(rlang)
})

# ---- Helper functions ----

get_cz_data <- function(dataset, filters) {
    suppressMessages({
        get_eurostat(dataset, time_format = "date")
    }) %>%
        filter(!!!filters) %>%
        arrange(TIME_PERIOD)
}

to_monthly_ts <- function(data, value_col = "values") {
    vals <- data[[value_col]]
    start_year <- as.numeric(format(min(data$TIME_PERIOD), "%Y"))
    start_month <- as.numeric(format(min(data$TIME_PERIOD), "%m"))
    ts(vals, start = c(start_year, start_month), frequency = 12)
}

# ---- Data retrieval + conversion ----

# Retail trade (target series)
retail_cze <- get_cz_data(
    "sts_trtu_m",
    quos(
        indic_bt == "VOL_SLS",
        nace_r2 == "G47",
        s_adj == "NSA",
        unit == "I10",
        geo == "CZ"
    )
)
retail_ts <- to_monthly_ts(retail_cze)

# Industrial production
inpro_cze <- get_cz_data(
    "sts_inpr_m",
    quos(
        indic_bt == "PRD",
        nace_r2 == "B-D",
        s_adj == "NSA",
        unit == "I21",
        geo == "CZ"
    )
)
inpro_ts <- to_monthly_ts(inpro_cze)

# Consumer price index (HICP)
conspri_cze <- get_cz_data(
    "prc_hicp_manr",
    quos(
        coicop == "CP01",
        geo == "CZ"
    )
)
conspri_ts <- to_monthly_ts(conspri_cze)

# Unemployment
unemployment_cze <- get_cz_data(
    "une_rt_m",
    quos(
        s_adj == "NSA",
        age == "TOTAL",
        unit == "PC_ACT",
        sex == "T",
        geo == "CZ"
    )
)
unemployment_ts <- to_monthly_ts(unemployment_cze)

# Consumer confidence
consumer_confidence_cze <- get_cz_data(
    "ei_bssi_m_r2",
    quos(
        geo == "CZ",
        indic == "BS-CSMCI-BAL",
        s_adj == "NSA"
    )
)
consumer_confidence_ts <- to_monthly_ts(consumer_confidence_cze)

# Producer prices
producer_prices_cze <- get_cz_data(
    "sts_inpp_m",
    quos(
        indic_bt == "PRC_PRR",
        geo == "CZ",
        nace_r2 == "B-E36",
        unit == "PCH_PRE"
    )
)
producer_prices_ts <- to_monthly_ts(producer_prices_cze)

# ---- Clean NAs ----

retail_ts              <- na.omit(retail_ts)
inpro_ts               <- na.omit(inpro_ts)
conspri_ts             <- na.omit(conspri_ts)
unemployment_ts        <- na.omit(unemployment_ts)
consumer_confidence_ts <- na.omit(consumer_confidence_ts)
producer_prices_ts     <- na.omit(producer_prices_ts)
