#********************************************
# Last names: Cayanan, Gildore, Go, Rodriguez
# Language: R
# Paradigm(s): Functional, Object-Oriented
#********************************************

con <- if (!interactive()) file("stdin", "r") else NULL

ANNUAL_INTEREST_RATE <- 0.05

options(width = 200) 

CSV_FILE <- "bank_transactions.csv"
CSV_COLUMNS <- c("account_name", "account_number", "date", "time",
                 "currency", "amount", "type", "current_balance")
MIN_INITIAL_DEPOSIT <- 5000
FIRST_ACCOUNT_NUMBER <- "1092000001"   # used only when the file has no accounts yet

new_account <- function(name, balance = 0, currency = "PHP", number = NA_character_) {
    structure(
        list(
            name = name,
            number = number,
            balance = balance,
            currency = currency
        ),
        class = "Account"
    )
}

deposit <- function(obj, amount) UseMethod("deposit")
deposit.Account <- function(obj, amount) {t
    obj$balance <- round(obj$balance + amount, 2)
    return(obj)
}

withdraw <- function(obj, amount) UseMethod("withdraw")
withdraw.Account <- function(obj, amount) {
    if (amount > obj$balance) {
        return(NULL)
    }
    obj$balance <- round(obj$balance - amount, 2)
    return(obj)
}

new_exchange_rates <- function() {
    structure(
        list(
            "1" = list(name = "Philippine Peso (PHP)", code = "PHP", rate = 1.00),
            "2" = list(name = "United States Dollar (USD)", code = "USD", rate = NA),
            "3" = list(name = "Japanese Yen (JPY)", code = "JPY", rate = NA),
            "4" = list(name = "British Pound Sterling (GBP)", code = "GBP", rate = NA),
            "5" = list(name = "Euro (EUR)", code = "EUR", rate = NA),
            "6" = list(name = "Chinese Yuan Renminni (CNY)", code = "CNY", rate = NA)
        ),
        class = "ExchangeRates"
    )
}

convert_amount <- function(rates_obj, amount, fromKey, toKey) UseMethod("convert_amount")
convert_amount.ExchangeRates <- function(rates_obj, amount, fromKey, toKey) {
    from_rate <- rates_obj[[fromKey]]$rate
    to_rate <- rates_obj[[toKey]]$rate
    
    if (is.na(from_rate) || is.na(to_rate)) {
        return(NA)
    }
    return(round(amount * from_rate / to_rate, 2))
}

update_rate <- function(rates_obj, key, new_rate) UseMethod("update_rate")
update_rate.ExchangeRates <- function(rates_obj, key, new_rate) {
    rates_obj[[key]]$rate <- new_rate
    return(rates_obj)
}

readInput <- function() {
    if (interactive()) {
        line <- readline()
    } else {
        line <- readLines(con, n = 1)
        if (length(line) == 0) {
            cat("\nEnd of input. Exiting program...\n")
            quit(save = "no")
        }
    }
    return(trimws(line))
}

askYN <- function(prompt) {
    while (TRUE) {
        cat(prompt)
        ans <- toupper(readInput())
        if (ans == "Y") return(TRUE)
        if (ans == "N") return(FALSE)
        cat("Please enter Y or N.\n")
    }
}

printCurrencyOptions <- function(rates) {
    for (key in names(rates)) {
        cat(sprintf("[%s] %s\n", key, rates[[key]]$name))
    }
}

askCurrency <- function(prompt, rates) {
    cat(prompt)
    key <- readInput()
    key <- gsub("\\[|\\]", "", key)
    
    if (is.null(rates[[key]])) {
        cat("Invalid currency option.\n")
        return(NULL)
    }
    return(key)
}

findAccountKey <- function(name, accounts) {
    if (length(accounts) == 0) return(NULL)
    target <- tolower(trimws(name))
    for (acc in names(accounts)) {
        if (tolower(trimws(acc)) == target) {
            return(acc)
        }
    }
    return(NULL)
}

# Builds the accounts list from the latest row of each account in the CSV file.
loadAccounts <- function() {
    accounts <- list()
    if (!file.exists(CSV_FILE)) {
        writeLines(paste(CSV_COLUMNS, collapse = ","), CSV_FILE)
        return(accounts)
    }

    tx <- read.csv(CSV_FILE, colClasses = "character", stringsAsFactors = FALSE)
    balance <- suppressWarnings(as.numeric(tx$current_balance))
    tx <- tx[!is.na(balance) & tx$account_name != "" & tx$account_number != "", ]
    if (nrow(tx) == 0) return(accounts)

    latest <- tx[!duplicated(tx$account_number, fromLast = TRUE), ]
    for (i in seq_len(nrow(latest))) {
        name <- latest$account_name[i]
        accounts[[name]] <- new_account(name,
                                        as.numeric(latest$current_balance[i]),
                                        latest$currency[i],
                                        latest$account_number[i])
    }
    return(accounts)
}

# Next account number = highest existing account number + 1
nextAccountNumber <- function(accounts) {
    nums <- suppressWarnings(as.numeric(vapply(accounts, function(a) a$number, character(1))))
    if (length(nums) == 0 || all(is.na(nums))) return(FIRST_ACCOUNT_NUMBER)
    return(sprintf("%.0f", max(nums, na.rm = TRUE) + 1))
}

# Appends one transaction row (acc must already hold the updated balance)
appendTransaction <- function(acc, type, amount) {
    now <- Sys.time()
    row <- data.frame(
        account_name = acc$name,
        account_number = acc$number,
        date = format(now, "%d/%m/%Y"),
        time = format(now, "%H:%M:%S"),
        currency = acc$currency,
        amount = sprintf("%.2f", amount),
        type = type,
        current_balance = sprintf("%.2f", acc$balance),
        stringsAsFactors = FALSE
    )
    write.table(row, CSV_FILE, sep = ",", append = TRUE,
                col.names = FALSE, row.names = FALSE, quote = FALSE)
}

# asks for an initial deposit and generates an account number
registerAccount <- function(accounts) {
    cat("Register Account\n")
    cat("Account Name: ")
    accName <- readInput()

    # First name Last name
    if (!grepl("^[^,]+\\s+[^,]+$", accName)) {
        cat("Invalid name. Use the format: First name Last name.\n\n")
        return(accounts)
    }

    if (!is.null(findAccountKey(accName, accounts))) {
        cat("Account already exists.\n\n")
        return(accounts)
    }

    cat("Initial Deposit: ")
    amt <- round(suppressWarnings(as.numeric(readInput())), 2)
    if (!is.finite(amt) || amt < MIN_INITIAL_DEPOSIT) {
        cat("Invalid initial deposit (minimum of Php. 5,000.00).\n\n")
        return(accounts)
    }

    accNum <- nextAccountNumber(accounts)
    accounts[[accName]] <- new_account(accName, amt, "PHP", accNum)
    appendTransaction(accounts[[accName]], "deposit", amt)

    cat("\nAccount created successfully!\n")
    cat(sprintf("Account Number: %s\n\n", accNum))
    return(accounts)
}

depositAmount <- function(accounts) {
    cat("Deposit Amount\n")
    cat("Account Name: ")
    accName <- readInput()

    accKey <- findAccountKey(accName, accounts)
    if (is.null(accKey)) {
        cat("Account not found!\n\n")
        return(accounts)
    }

    acc <- accounts[[accKey]]
    cat(sprintf("Current Balance: %.2f\n", acc$balance))
    cat(sprintf("Currency: %s\n\n", acc$currency))

    cat("Deposit Amount: ")
    amt <- round(suppressWarnings(as.numeric(readInput())), 2)   
    if (!is.finite(amt) || amt <= 0) {
        cat("Invalid deposit amount.\n\n")
        return(accounts)
    }

    accounts[[accKey]] <- deposit(acc, amt)
    appendTransaction(accounts[[accKey]], "deposit", amt)
    cat(sprintf("Updated Balance: %.2f\n\n", accounts[[accKey]]$balance))
    return(accounts)
}

withdrawAmount <- function(accounts) {
    cat("Withdraw Amount\n")
    cat("Account Name: ")
    accName <- readInput()

    accKey <- findAccountKey(accName, accounts)
    if (is.null(accKey)) {
        cat("Account not found!\n\n")
        return(accounts)
    }

    acc <- accounts[[accKey]]
    cat(sprintf("Current Balance: %.2f\n", acc$balance))
    cat(sprintf("Currency: %s\n\n", acc$currency))

    cat("Withdraw Amount: ")
    amt <- round(suppressWarnings(as.numeric(readInput())), 2)
    if (!is.finite(amt) || amt <= 0) {
        cat("Invalid withdraw amount.\n\n")
        return(accounts)
    }

    updated_acc <- withdraw(acc, amt)
    if (is.null(updated_acc)) {
        cat("Insufficient funds.\n\n")
        return(accounts)
    }

    accounts[[accKey]] <- updated_acc
    appendTransaction(accounts[[accKey]], "withdrawal", amt)
    cat(sprintf("Updated Balance: %.2f\n\n", accounts[[accKey]]$balance))
    return(accounts)
}

currencyExchange <- function(rates) {
    again <- TRUE
    while (again) {
        cat("Foreign Currency Exchange\n")
        cat("Source Currency Option:\n")
        printCurrencyOptions(rates)
        srcKey <- askCurrency("\nSource Currency: ", rates)

        if (!is.null(srcKey)) {
            if (is.na(rates[[srcKey]]$rate)) {
                cat("Exchange rate has not been recorded for that currency.\n")
            } else {
                cat("Source Amount: ")
                srcAmt <- suppressWarnings(as.numeric(readInput()))

                if (!is.finite(srcAmt) || srcAmt <= 0) {
                    cat("Invalid source amount.\n")
                } else {
                    cat("\nExchanged Currency Options:\n")
                    printCurrencyOptions(rates)
                    dstKey <- askCurrency("\nExchange Currency: ", rates)

                    if (!is.null(dstKey)) {
                        if (is.na(rates[[dstKey]]$rate)) {
                            cat("Exchange rate has not been recorded for that currency.\n")
                        } else {
                            exAmt <- convert_amount(rates, srcAmt, srcKey, dstKey)
                            cat(sprintf("Exchange Amount: %.2f\n", exAmt))
                        }
                    }
                }
            }
        }
        again <- askYN("\nConvert another currency (Y/N)? . . . ")
        cat("\n")
    }
}

recordRates <- function(rates) {
    cat("Record Exchange Rate\n")
    printCurrencyOptions(rates)

    cat("\nSelect Foreign Currency: ")
    choice <- readInput()
    choice <- gsub("\\[|\\]", "", choice)

    if (is.null(rates[[choice]])) {
        cat("Invalid input.\n\n")
        return(rates)
    }

    if (choice == "1") {
        cat("PHP is the base currency and is always 1.00.\n\n")
        return(rates)
    }

    cat("Exchange Rate: ")
    rateInput <- readInput()
    newRate <- suppressWarnings(as.numeric(rateInput))

    if (!is.finite(newRate) || newRate <= 0) {
        cat("Invalid exchange rate value.\n\n")
        return(rates)
    }

    rates <- update_rate(rates, choice, newRate)
    cat("\n")
    return(rates)
}

showInterest <- function(accounts) {
    cat("Show Interest Amount\n")
    cat("Account Name: ")
    accName <- readInput()

    accKey <- findAccountKey(accName, accounts)
    if (is.null(accKey)) {
        cat("Account not found!\n\n")
        return()
    }

    acc <- accounts[[accKey]]
    cat(sprintf("Current Balance: %.2f\n", acc$balance))
    cat(sprintf("Currency: %s\n", acc$currency))
    cat(sprintf("Interest Rate: %g%%\n\n", ANNUAL_INTEREST_RATE * 100))

    cat("Total Number of Days: ")
    raw_days <- readInput()
    clean_days <- gsub("[^0-9]", "", raw_days)
    days <- suppressWarnings(as.numeric(clean_days))

    if (!is.finite(days) || days < 1) {
        cat("Invalid number of days.\n\n")
        return()
    }

    balance <- acc$balance
    cat("\nDay | Interest | Balance |\n")
    for (day in seq_len(days)) {
        interest <- round(balance * ANNUAL_INTEREST_RATE / 365, 2)
        balance <- balance + interest
        cat(sprintf("%d | %.2f | %.2f |\n", day, interest, balance))
    }
    cat("\n")
}

# Reads the CSV, logs the row count, keeps PHP rows only, validates and cleans.
# Incomplete / unparseable rows are filtered out (not imputed).
# Returns a cleaned data frame sorted by date and time, or NULL on failure.
loadTransactions <- function() {
    if (!file.exists(CSV_FILE)) {
        cat(sprintf("\nFile not found: %s\n", CSV_FILE))
        return(NULL)
    }

    raw <- tryCatch(
        read.csv(CSV_FILE, colClasses = "character", stringsAsFactors = FALSE, strip.white = TRUE),
        error = function(e) NULL
    )
    if (is.null(raw) || !all(CSV_COLUMNS %in% names(raw))) {
        cat("\nUnable to read the file (missing or incorrect columns).\n")
        return(NULL)
    }

    totalRows <- nrow(raw)
    raw <- raw[!is.na(raw$currency) & toupper(raw$currency) == "PHP", ]   # PHP only
    phpRows <- nrow(raw)

    # Parse and validate
    dt <- as.POSIXct(strptime(paste(raw$date, raw$time), "%d/%m/%Y %H:%M:%S", tz = "UTC"))
    amount <- suppressWarnings(as.numeric(gsub(",", "", raw$amount)))
    balance <- suppressWarnings(as.numeric(gsub(",", "", raw$current_balance)))
    type <- tolower(raw$type)

    blank <- function(x) is.na(x) | x == ""
    missingVals <- blank(raw$account_name) | blank(raw$account_number) | blank(raw$date) |
                   blank(raw$time) | blank(raw$amount) | blank(raw$type) | blank(raw$current_balance)
    badDate <- !missingVals & is.na(dt)
    badNumber <- !missingVals & (is.na(amount) | is.na(balance) | amount <= 0)
    badType <- !missingVals & !(type %in% c("deposit", "withdrawal"))
    valid <- !(missingVals | badDate | badNumber | badType)

    cat(sprintf("\nProcessing dataset... (%s rows loaded, %s filtered for PHP currency)\n",
                format(totalRows, big.mark = ","), format(phpRows, big.mark = ",")))
    cat(sprintf("Validation: %d missing-value rows, %d invalid dates, %d invalid amounts, %d invalid types (filtered out)\n",
                sum(missingVals), sum(badDate), sum(badNumber), sum(badType)))
    cat(sprintf("Clean rows: %s\n", format(sum(valid), big.mark = ",")))

    if (sum(valid) == 0) {
        cat("No valid transactions to process.\n")
        return(NULL)
    }

    tx <- data.frame(
        name = raw$account_name[valid],
        number = raw$account_number[valid],
        datetime = dt[valid],
        date = as.Date(dt[valid], tz = "UTC"),
        type = type[valid],
        amount = amount[valid],
        balance = balance[valid],
        stringsAsFactors = FALSE
    )
    tx <- tx[order(tx$datetime), ]
    return(tx)
}

fmtNum <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

# Same daily compounding as showInterest(), used for the 30-day projection
projectInterest <- function(balance, days) {
    start <- balance
    for (day in seq_len(days)) {
        balance <- balance + round(balance * ANNUAL_INTEREST_RATE / 365, 2)
    }
    return(round(balance - start, 2))
}

# Based on last month's average daily balance
reportPrivilegeTiers <- function(tx, days, refDate) {
    rows <- lapply(split(tx, tx$number), function(a) {
        # last balance on or before each day, 0 before opening
        idx <- findInterval(as.numeric(days), as.numeric(a$date))
        eod <- c(0, a$balance)[idx + 1]
        data.frame(
            AccountName = a$name[1],
            AccountAge = as.integer(refDate - min(a$date)),
            CurrentBalance = a$balance[nrow(a)],
            AverageDailyBalance = sum(eod) / length(days),
            stringsAsFactors = FALSE
        )
    })
    df <- do.call(rbind, rows)
    df <- df[df$AverageDailyBalance >= 100000, ]
    df$PrivilegeTier <- ifelse(df$AverageDailyBalance < 500000, "Silver",
                        ifelse(df$AverageDailyBalance < 1000000, "Gold", "Platinum"))
    df[order(-df$AverageDailyBalance, df$AccountName), ]
}

# Interest Expense Projection (next 30 days, latest balance >= 10,000)
reportInterestProjection <- function(tx) {
    latest <- tx[!duplicated(tx$number, fromLast = TRUE), ]
    latest <- latest[latest$balance >= 10000, ]
    df <- data.frame(
        AccountName = latest$name,
        CurrentBalance = latest$balance,
        ExpectedInterest = vapply(latest$balance, projectInterest, numeric(1), days = 30),
        stringsAsFactors = FALSE
    )
    df[order(-df$ExpectedInterest, df$AccountName), ]
}

# Suspicious Client Behavior (per account per day with transactions)
# TurnoverVelocity is undefined when nothing was deposited that day, so it is shown as N/A and only the withdrawal threshold can flag that day.
reportSuspicious <- function(tx) {
    tx$w <- ifelse(tx$type == "withdrawal", tx$amount, 0)
    tx$dep <- ifelse(tx$type == "deposit", tx$amount, 0)
    tx$nd <- as.numeric(tx$type == "deposit")
    agg <- aggregate(cbind(w, dep, nd) ~ name + date, data = tx, FUN = sum)

    velocity <- ifelse(agg$dep > 0, agg$w / agg$dep * 100, NA)
    suspicious <- agg$w >= 500000 | (!is.na(velocity) & velocity >= 90)
    df <- data.frame(
        AccountName = agg$name,
        Date = agg$date,
        TotalWithdrawalAmounts = agg$w,
        NumberOfDeposits = agg$nd,
        TotalDepositAmounts = agg$dep,
        TurnoverVelocity = velocity,
        RiskFlagLevel = ifelse(suspicious, "Suspicious", "Normal"),
        stringsAsFactors = FALSE
    )
    # Ascending by Date, then Suspicious before Normal
    df[order(df$Date, df$RiskFlagLevel == "Normal", df$AccountName), ]
}

# Client Savings Retention Report
# Justification: measures the percentage of cumulative deposited funds retained in each account to distinguish long-term savers from pass-through accounts.
reportSavingsRetention <- function(tx) {
    rows <- lapply(split(tx, tx$number), function(a) {
        totDep <- sum(a$amount[a$type == "deposit"])
        totWd <- sum(a$amount[a$type == "withdrawal"])
        curBal <- a$balance[nrow(a)]
        retRate <- if (totDep > 0) (curBal / totDep) * 100 else NA_real_

        profile <- if (is.na(retRate)) {
            "Unclassified"
        } else if (retRate >= 50) {
            "High Saver"
        } else if (retRate >= 20) {
            "Moderate Saver"
        } else {
            "Pass-Through"
        }

        data.frame(
            AccountName = a$name[1],
            TotalDeposited = totDep,
            TotalWithdrawn = totWd,
            CurrentBalance = curBal,
            RetentionRatePercent = retRate,
            ClientProfile = profile,
            stringsAsFactors = FALSE
        )
    })
    df <- do.call(rbind, rows)
    df[order(-df$RetentionRatePercent, df$AccountName, na.last = TRUE), ]
}

# Shows the first 2 rows as a preview and exports the full table to a CSV file
exportReport <- function(title, df, file) {
    cat(sprintf("%s\n", title))
    if (nrow(df) > 0) print(head(df, 2), row.names = FALSE) else cat("(no rows)\n")
    write.csv(df, file, row.names = FALSE)
    cat(sprintf("\n(Full table exported to %s)\n\n", file))
}

writeSummary <- function(tx, interestDf) {
    latest <- tx[!duplicated(tx$number, fromLast = TRUE), ]
    json <- sprintf(
        '{"total_accounts": %d, "total_deposits": %.2f, "total_withdrawals": %.2f, "total_balance": %.2f, "total_interest_expense": %.2f}',
        length(unique(tx$number)),
        sum(tx$amount[tx$type == "deposit"]),
        sum(tx$amount[tx$type == "withdrawal"]),
        sum(latest$balance),
        sum(interestDf$ExpectedInterest)
    )
    writeLines(json, "summary.json")
    cat("Summary State (summary.json):\n")
    cat(json, "\n\n", sep = "")
}

generateAllReports <- function(tx) {
    # Reference date = latest date in the data; "last month" = the previous calendar month
    refDate <- max(tx$date)
    monthEnd <- as.Date(format(refDate, "%Y-%m-01")) - 1
    days <- seq(as.Date(format(monthEnd, "%Y-%m-01")), monthEnd, by = "day")

    cat("\nGenerating reports...\n")
    cat(sprintf("Reporting period (last month): %s to %s\n",
                format(days[1], "%d/%m/%Y"), format(monthEnd, "%d/%m/%Y")))
    cat("Outputs saved to individual files...\n\n")

    r1 <- reportPrivilegeTiers(tx, days, refDate)
    out1 <- data.frame(AccountName = r1$AccountName, AccountAge = r1$AccountAge,
                       CurrentBalance = fmtNum(r1$CurrentBalance),
                       AverageDailyBalance = fmtNum(r1$AverageDailyBalance),
                       PrivilegeTier = r1$PrivilegeTier, stringsAsFactors = FALSE)
    exportReport("Report 1: Banking Privilege Tiers", out1, "report1_banking_privilege_tiers.csv")

    r2 <- reportInterestProjection(tx)
    out2 <- data.frame(AccountName = r2$AccountName, CurrentBalance = fmtNum(r2$CurrentBalance),
                       ExpectedInterest = fmtNum(r2$ExpectedInterest), stringsAsFactors = FALSE)
    exportReport("Report 2: Interest Expense Projection", out2, "report2_interest_expense_projection.csv")

    r3 <- reportSuspicious(tx)
    out3 <- data.frame(AccountName = r3$AccountName, Date = format(r3$Date, "%d/%m/%Y"),
                       TotalWithdrawalAmounts = fmtNum(r3$TotalWithdrawalAmounts),
                       NumberOfDeposits = r3$NumberOfDeposits,
                       TotalDepositAmounts = fmtNum(r3$TotalDepositAmounts),
                       TurnoverVelocity = ifelse(is.na(r3$TurnoverVelocity), "N/A", fmtNum(r3$TurnoverVelocity)),
                       RiskFlagLevel = r3$RiskFlagLevel, stringsAsFactors = FALSE)
    exportReport("Report 3: Suspicious Client Behavior", out3, "report3_suspicious_client_behavior.csv")

    r4 <- reportSavingsRetention(tx)
    out4 <- data.frame(
        AccountName = r4$AccountName,
        TotalDeposited = fmtNum(r4$TotalDeposited),
        TotalWithdrawn = fmtNum(r4$TotalWithdrawn),
        CurrentBalance = fmtNum(r4$CurrentBalance),
        RetentionRatePercent = ifelse(is.na(r4$RetentionRatePercent), "N/A", fmtNum(r4$RetentionRatePercent)),
        ClientProfile = r4$ClientProfile,
        stringsAsFactors = FALSE
    )
    exportReport("Report 4: Client Savings Retention", out4, "report4_client_savings_retention.csv")

    writeSummary(tx, r2)
}

# generate Reports submenu, returns the loaded transactions so they are kept between visits
generateReportsMenu <- function(tx) {
    while (TRUE) {
        cat("Generate Reports\n\n")
        cat("[1] Load the file\n")
        cat("[2] Generate Reports\n")
        cat("[0] Back to the Main Menu\n")
        cat("Enter choice: ")
        choice <- readInput()

        if (choice == "1") {
            loaded <- loadTransactions()
            if (!is.null(loaded)) tx <- loaded
            cat("\n")
        } else if (choice == "2") {
            if (is.null(tx)) {
                cat("\nPlease load the file first.\n\n")
            } else {
                generateAllReports(tx)
                return(tx)
            }
        } else if (choice == "0") {
            cat("\n")
            return(tx)
        } else {
            cat("\nInvalid option selected.\n\n")
        }
    }
}

accounts <- loadAccounts()   
exchangeRates <- new_exchange_rates()
reportData <- NULL           

repeatPrompts <- c(
    "1" = "Register another account? (Y/N): ",
    "2" = "Deposit another amount? (Y/N): ",
    "3" = "Withdraw another amount? (Y/N): "
)

running <- TRUE
while (running) {
    cat("Select Transaction:\n")
    cat("[1] Register Account\n")
    cat("[2] Deposit Amount\n")
    cat("[3] Withdraw Amount\n")
    cat("[4] Currency Exchange\n")
    cat("[5] Record Exchange Rates\n")
    cat("[6] Show Interest Amount\n")
    cat("[7] Generate Reports\n")
    cat("[0] Exit\n\n")

    cat("Choice: ")
    choice <- readInput()

    if (choice == "0") {
        cat("Exiting program... \n")
        running <- FALSE
    } else if (choice %in% c("1", "2", "3", "4", "5", "6", "7")) {
        cat("\n")
        backToMenu <- FALSE
        while (!backToMenu) {
            switch(
                choice,
                "1" = accounts <- registerAccount(accounts),
                "2" = accounts <- depositAmount(accounts),
                "3" = accounts <- withdrawAmount(accounts),
                "4" = currencyExchange(exchangeRates),
                "5" = exchangeRates <- recordRates(exchangeRates),
                "6" = showInterest(accounts),
                "7" = reportData <- generateReportsMenu(reportData)
            )

            if (choice %in% c("4", "7")) {
                backToMenu <- TRUE
            } else if (choice %in% c("1", "2", "3")) {
                backToMenu <- !askYN(repeatPrompts[[choice]])
                cat("\n")
            } else {
                backToMenu <- askYN("Back to the Main Menu (Y/N): ")
                cat("\n")
            }
        }
    } else {
        cat("Invalid option selected.\n\n")
    }
}

if (!interactive() && !is.null(con)) {
    close(con)
}
