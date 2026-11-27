import java.io.File
import java.time.LocalDate
import java.time.LocalTime
import java.time.YearMonth
import java.time.format.DateTimeFormatter
import java.time.format.ResolverStyle
import java.time.temporal.ChronoUnit
import java.util.Locale
import java.util.Scanner
import kotlin.math.round


/********************
Last names: Cayanan, Gildore, Go, Rodriguez
Language: Kotlin
Paradigm(s): Procedural, Imperative
 ********************/


// Global shared scanner instance for standard input
val scanner = Scanner(System.`in`)

// File used for saving accounts and transactions (same columns as the supplied CSV)
var transactionFileName = "bank_transactions.csv"
val transactionHeader = "account_name,account_number,date,time,currency,amount,type,current_balance"

// Date and time formats for bank transactions
val dateFormat = DateTimeFormatter.ofPattern("dd/MM/uuuu", Locale.US)
val timeFormat = DateTimeFormatter.ofPattern("HH:mm:ss", Locale.US)
val inputDateFormat = DateTimeFormatter.ofPattern("d/M/uuuu", Locale.US).withResolverStyle(ResolverStyle.STRICT)
val inputTimeFormat = DateTimeFormatter.ofPattern("H:mm:ss", Locale.US).withResolverStyle(ResolverStyle.STRICT)

// Data models used when reading the bank transaction file
// Account numbers are used as keys because two clients can have the same name.
data class BankAccount(
    val accountName: String,
    val accountNumber: String,
    var openedOn: LocalDate,
    var currentBalance: Double
)

data class BankTransaction(
    val accountName: String,
    val accountNumber: String,
    val date: LocalDate,
    val time: LocalTime,
    val currency: String,
    val amount: Double,
    val type: String,
    val currentBalance: Double
)

// Store the report title, output file name, column headings, and formatted records.
data class BankReport(
    val title: String,
    val fileName: String,
    val columns: List<String>,
    val rows: List<List<String>>
)

// Accumulate deposits and withdrawals for one account on a specific date.
data class DailyActivity(
    val accountName: String,
    val date: LocalDate,
    var totalWithdrawals: Double = 0.0,
    var numberOfDeposits: Int = 0,
    var totalDeposits: Double = 0.0
)

// State Management: Transaction history and accounts loaded from the CSV file
val transactions = mutableListOf<BankTransaction>()
val accounts = linkedMapOf<String, BankAccount>()
var activeAccount: String = ""  // Stores the selected 10-digit account number
var highestRecordedAccountNumber = 999999999L

// Supported currencies array (currency exchange remains a display-only feature)
val currencyNames = arrayOf(
    "Philippine Peso (PHP)",
    "United States Dollar (USD)",
    "Japanese Yen (JPY)",
    "British Pound Sterling (GBP)",
    "Euro (EUR)",
    "Chinese Yuan Renminbi (CNY)"
)

// Initial exchange rates relative to Philippine Peso (PHP) Base Currency
val exchangeRates = doubleArrayOf(1.0, 62.00, 0.40, 84.00, 72.00, 9.00)


fun main(args: Array<String>) {
    scanner.useLocale(Locale.US)

    // Optionally specify the CSV path: java -jar BankingApp.jar bank_transactions.csv
    if (args.isNotEmpty()) {
        transactionFileName = args[0]
    }

    // Load existing accounts on startup so deposits and withdrawals are persistent.
    loadTransactions(false)
    var running = true

    while (running) {
        // Display Main Navigation Menu
        println("Select Transaction:")
        println("\t[1] Register Account")
        println("\t[2] Deposit Amount")
        println("\t[3] Withdraw Amount")
        println("\t[4] Currency Exchange")
        println("\t[5] Record Exchange Rates")
        println("\t[6] Show Interest Amount")
        println("\t[7] Generate Reports")
        print("Choice: ")

        // Capture and log user selection
        val choice = scanner.nextLine().trim()
        println("***Choice = " + choice + "\n")

        // Route to the appropriate module based on choice
        val continueRunning = when (choice) {
            "1" -> registerAccountName()
            "2" -> depositAmount()
            "3" -> withdrawAmount()
            "4" -> currencyExchange()
            "5" -> recordExchangeRate()
            "6" -> showInterestAmount()
            "7" -> generateReports()
            else -> {
                println("Invalid selection. Please choose options 1 to 7.\n")
                true
            }
        }

        // Check if user chose to exit via the Y/N prompt
        if (!continueRunning) {
            running = false
        } else {
            println("--------------------------------------------------\n")
        }
    }
}

// Return false only when the user chooses to exit the application.
fun promptBackToMenu(): Boolean {
    print("Back to the Main Menu (Y/N): ")
    val ans = scanner.nextLine().trim().uppercase()
    if (ans == "N") {
        println("Exiting application. Goodbye!")
        return false
    }
    return true
}

// Formatting helpers used by transactions, reports, and JSON
// Round monetary values to two decimal places before storing or displaying them.
fun roundToCents(value: Double): Double {
    return round(value * 100.0) / 100.0
}

// Format amounts without thousands separators for transaction storage and JSON.
fun formatAmount(value: Double): String {
    return String.format(Locale.US, "%.2f", roundToCents(value))
}

// Include thousands separators for readable monetary values in reports.
fun formatReportAmount(value: Double): String {
    return String.format(Locale.US, "%,.2f", roundToCents(value))
}

// Remove optional commas and reject invalid or non-finite numeric input.
fun parseAmount(input: String): Double? {
    val amount = input.trim().replace(",", "").toDoubleOrNull()
    if (amount == null || !amount.isFinite()) {
        return null
    }
    return amount
}

// Read quoted CSV fields correctly (including names such as "Dela Cruz, Juan").
fun parseCsvLine(line: String): List<String> {
    val fields = mutableListOf<String>()
    val value = StringBuilder()
    var inQuotes = false
    var index = 0

    // Scan each character while tracking whether it belongs to a quoted field.
    while (index < line.length) {
        val character = line[index]
        when {
            // Treat two consecutive quotation marks inside a quoted field as one literal quote.
            character == '"' && inQuotes && index + 1 < line.length && line[index + 1] == '"' -> {
                value.append('"')
                index++
            }
            character == '"' -> inQuotes = !inQuotes
            // Separate fields only when the comma is outside quotation marks.
            character == ',' && !inQuotes -> {
                fields.add(value.toString())
                value.setLength(0)
            }
            else -> value.append(character)
        }
        index++
    }

    if (inQuotes) {
        throw IllegalArgumentException("Unclosed quotation mark")
    }

    // Include the final field even when the line does not end with a comma.
    fields.add(value.toString())
    return fields
}

// Escape special characters so values containing commas remain in one CSV field.
fun csvValue(value: String): String {
    if (value.contains(',') || value.contains('"') || value.contains('\n')) {
        return "\"" + value.replace("\"", "\"\"") + "\""
    }
    return value
}

fun csvRow(values: List<String>): String {
    return values.joinToString(",") { csvValue(it) }
}

// Read, validate, filter PHP, and clean the CSV file.
fun loadTransactions(showDetails: Boolean): Boolean {
    val file = File(transactionFileName)
    if (!file.exists()) {
        println("Transaction file not found: ${file.path}")
        println("Place bank_transactions.csv beside the program, or register a new account.\n")
        return false
    }

    // Track valid transactions and excluded records before updating the shared state.
    val loadedTransactions = mutableListOf<BankTransaction>()
    var totalRows = 0
    var nonPhpRows = 0
    var invalidRows = 0
    var highestInFile = 999999999L
    val errors = mutableListOf<String>()

    try {
        file.bufferedReader(Charsets.UTF_8).use { reader ->
            // Remove the optional UTF-8 byte order mark and normalize column headings.
            val header = reader.readLine()?.removePrefix("\uFEFF") ?: ""
            val fields = parseCsvLine(header).map { it.trim().lowercase() }
            val required = transactionHeader.split(",")

            if (fields.size != required.size || !fields.containsAll(required)) {
                println("Error: CSV file has missing or unsupported column headings.")
                println("Expected: $transactionHeader")
                return false
            }

            // Get column positions from the header instead of assuming their order.
            val positions = required.map { fields.indexOf(it) }
            var lineNumber = 1

            while (true) {
                val line = reader.readLine() ?: break
                lineNumber++
                if (line.isBlank()) {
                    continue
                }
                totalRows++

                try {
                    val values = parseCsvLine(line)
                    if (values.size != fields.size) {
                        throw IllegalArgumentException("Incorrect number of columns")
                    }
                    val data = positions.map { values[it].trim() }
                    // Include other currencies when finding the highest used account number.
                    if (data[1].matches(Regex("[0-9]{10}"))) {
                        highestInFile = maxOf(highestInFile, data[1].toLong())
                    }
                    // Reject rows with missing required fields.
                    if (data.any { it.isEmpty() }) {
                        throw IllegalArgumentException("Missing required value")
                    }

                    // Only PHP transactions are included in the banking ledger and reports.
                    val currency = data[4].uppercase()
                    if (currency != "PHP") {
                        nonPhpRows++
                        continue
                    }

                    val accountNumber = data[1]
                    if (!accountNumber.matches(Regex("[0-9]{10}"))) {
                        throw IllegalArgumentException("Account number must have 10 digits")
                    }

                    // The uploaded CSV allows a one-digit hour, such as 8:22:00.
                    val date = LocalDate.parse(data[2], inputDateFormat)
                    val time = LocalTime.parse(data[3], inputTimeFormat)
                    val amount = parseAmount(data[5])
                    val balance = parseAmount(data[7])
                    val type = data[6].lowercase()

                    if (amount == null || balance == null || amount <= 0.0 || balance < 0.0) {
                        throw IllegalArgumentException("Invalid amount or current balance")
                    }
                    if (type != "deposit" && type != "withdrawal") {
                        throw IllegalArgumentException("Invalid transaction type")
                    }

                    // Store the validated transaction with monetary values rounded to cents.
                    loadedTransactions.add(
                        BankTransaction(data[0], accountNumber, date, time, currency,
                            roundToCents(amount), type, roundToCents(balance))
                    )
                } catch (e: Exception) {
                    // Count invalid records and retain only the first five error messages.
                    invalidRows++
                    if (errors.size < 5) {
                        errors.add("Line $lineNumber: ${e.message}")
                    }
                }
            }
        }
    } catch (e: Exception) {
        println("Error reading CSV: ${e.message}")
        return false
    }

    // Replace the old in-memory data only after the file is successfully read.
    transactions.clear()
    transactions.addAll(loadedTransactions)
    accounts.clear()
    highestRecordedAccountNumber = highestInFile

    // Rebuild account information from the loaded transaction history.
    for (transaction in transactions) {
        val account = accounts[transaction.accountNumber]
        if (account == null) {
            accounts[transaction.accountNumber] = BankAccount(
                transaction.accountName, transaction.accountNumber,
                transaction.date, transaction.currentBalance
            )
        } else {
            if (transaction.date.isBefore(account.openedOn)) {
                account.openedOn = transaction.date
            }
            // The last saved row represents the latest recorded balance.
            account.currentBalance = transaction.currentBalance
        }
    }

    // Clear the selected account if it no longer exists in the loaded data.
    if (accounts[activeAccount] == null) {
        activeAccount = ""
    }

    // Display the dataset processing summary only when requested from the reports menu.
    if (showDetails) {
        println("Processing dataset...")
        println("Total rows read: $totalRows")
        println("PHP transactions loaded: ${transactions.size}")
        println("Other currencies excluded: $nonPhpRows")
        println("Invalid rows excluded: $invalidRows")
        println("Accounts loaded: ${accounts.size}")
        for (error in errors) {
            println("  $error")
        }
        println()
    }
    return true
}

// Save a PHP transaction using the supplied CSV structure.
fun saveTransaction(transaction: BankTransaction): Boolean {
    val file = File(transactionFileName)
    // Convert transaction fields to the expected CSV column order.
    val row = csvRow(listOf(
        transaction.accountName,
        transaction.accountNumber,
        transaction.date.format(dateFormat),
        transaction.time.format(timeFormat),
        transaction.currency,
        formatAmount(transaction.amount),
        transaction.type,
        formatAmount(transaction.currentBalance)
    ))

    try {
        if (!file.exists()) {
            file.writeText(transactionHeader + "\n", Charsets.UTF_8)
        } else {
            // Prevent appending data to a file with a different column layout.
            val savedHeader = file.bufferedReader(Charsets.UTF_8).use {
                it.readLine()?.removePrefix("\uFEFF")
            }
            if (savedHeader != transactionHeader) {
                println("Error: CSV column layout does not match the supplied transaction file.")
                return false
            }
        }
        file.appendText(row + "\n", Charsets.UTF_8)
    } catch (e: Exception) {
        println("Error saving transaction: ${e.message}")
        return false
    }

    // Update the in-memory ledger only after the transaction has been saved successfully.
    transactions.add(transaction)
    highestRecordedAccountNumber = maxOf(highestRecordedAccountNumber, transaction.accountNumber.toLong())
    val account = accounts[transaction.accountNumber]
    if (account == null) {
        accounts[transaction.accountNumber] = BankAccount(
            transaction.accountName, transaction.accountNumber,
            transaction.date, transaction.currentBalance
        )
    } else {
        account.currentBalance = transaction.currentBalance
        if (transaction.date.isBefore(account.openedOn)) {
            account.openedOn = transaction.date
        }
    }
    return true
}

// Generate the next available 10-digit account number without exceeding its limit.
fun nextAccountNumber(): String? {
    val highest = highestRecordedAccountNumber
    if (highest >= 9999999999L) {
        return null
    }
    return (highest + 1).toString().padStart(10, '0')
}

fun registerAccountName(): Boolean {
    println("Register Account")
    print("Account Name (First name Last name): ")
    val name = scanner.nextLine().trim()

    // Require at least two name components before registering the account.
    if (name.split(Regex("\\s+")).size < 2) {
        println("Error: Please provide both first name and last name.")
        return promptBackToMenu()
    }

    print("Initial Deposit (minimum PHP 5,000.00): ")
    val depositStr = scanner.nextLine().trim()
    val depositInput = parseAmount(depositStr)

    // Enforce the minimum initial deposit of PHP 5,000.00.
    if (depositInput == null || depositInput < 5000.0) {
        println("Error: Initial deposit must be at least PHP 5,000.00.")
        return promptBackToMenu()
    }
    val depositVal = roundToCents(depositInput)

    val accountNumber = nextAccountNumber()
    if (accountNumber == null) {
        println("Error: No more 10-digit account numbers are available.")
        return promptBackToMenu()
    }

    // Record account registration as the first deposit transaction.
    val now = LocalDate.now()
    val time = LocalTime.now()
    val transaction = BankTransaction(
        name, accountNumber, now, time, "PHP",
        roundToCents(depositVal), "deposit", roundToCents(depositVal)
    )

    // Set the newly registered account as the active account after saving.
    if (saveTransaction(transaction)) {
        activeAccount = accountNumber
        println("\nAccount created successfully!")
        println("Account Name: $name")
        println("Account Number: $accountNumber")
        println("Current Balance: PHP " + formatReportAmount(transaction.currentBalance))
    }

    return promptBackToMenu()
}

// Allow the user to select a loaded account by its number or name.
fun selectAccount(): BankAccount? {
    if (accounts.isEmpty()) {
        println("No accounts found. Register an account or load the CSV file first.")
        return null
    }

    val current = accounts[activeAccount]
    if (current != null) {
        println("Current Account: ${current.accountName} (${current.accountNumber})")
    }

    print("Account Number or Name (Enter to use current account): ")
    val input = scanner.nextLine().trim()
    // Reuse the active account when the user presses Enter without entering a name or number.
    if (input.isEmpty() && current != null) {
        return current
    }

    // Search by exact account number or case-insensitive account name.
    val matches = accounts.values.filter {
        it.accountNumber == input || it.accountName.equals(input, ignoreCase = true)
    }

    if (matches.isEmpty()) {
        println("Error: Account not found.")
        return null
    }

    // Resolve duplicate account names by asking for the unique account number.
    if (matches.size > 1) {
        println("Multiple accounts match that name:")
        for (account in matches) {
            println("  ${account.accountNumber} - ${account.accountName}")
        }
        print("Enter the 10-digit Account Number: ")
        val number = scanner.nextLine().trim()
        val selected = matches.firstOrNull { it.accountNumber == number }
        if (selected == null) {
            println("Error: Invalid account number.")
            return null
        }
        activeAccount = selected.accountNumber
        return selected
    }

    activeAccount = matches[0].accountNumber
    return matches[0]
}

fun depositAmount(): Boolean {
    println("Deposit Amount")
    val account = selectAccount() ?: return promptBackToMenu()

    // Retrieve the current balance for the selected account
    val currentBalance = account.currentBalance
    println("Account Name: ${account.accountName}")
    println("Current Balance: " + formatAmount(currentBalance))
    println("Currency: PHP")

    print("Deposit Amount: ")
    val depositStr = scanner.nextLine().trim()
    val depositVal = parseAmount(depositStr)?.let { roundToCents(it) }

    // Reject invalid or non-positive deposit amounts after rounding.
    if (depositVal == null || depositVal <= 0.0) {
        println("Error: Deposit amount must be greater than zero.")
        return promptBackToMenu()
    }

    // Save the new balance and the full transaction to the CSV file.
    val newBalance = roundToCents(currentBalance + depositVal)
    if (!newBalance.isFinite()) {
        println("Error: Deposit amount is too large.")
        return promptBackToMenu()
    }
    val transaction = BankTransaction(
        account.accountName, account.accountNumber, LocalDate.now(), LocalTime.now(),
        "PHP", roundToCents(depositVal), "deposit", newBalance
    )

    // Display the updated balance only after saving the deposit.
    if (saveTransaction(transaction)) {
        println("***")
        println("Account Name = ${account.accountName} Deposit Amount = " + formatAmount(depositVal))
        println("Updated Balance: " + formatAmount(newBalance))
    }

    return promptBackToMenu()
}

fun withdrawAmount(): Boolean {
    println("Withdraw Amount")
    val account = selectAccount() ?: return promptBackToMenu()

    // Retrieve the current balance for the selected account
    val currentBalance = account.currentBalance
    println("Account Name: ${account.accountName}")
    println("Current Balance: " + formatAmount(currentBalance))
    println("Currency: PHP")

    print("Withdraw Amount: ")
    val withdrawStr = scanner.nextLine().trim()
    val withdrawVal = parseAmount(withdrawStr)?.let { roundToCents(it) }

    // Reject invalid or non-positive withdrawal amounts after rounding.
    if (withdrawVal == null || withdrawVal <= 0.0) {
        println("Error: Withdrawal amount must be greater than zero.")
        return promptBackToMenu()
    }

    // Ensure the withdrawal amount does not exceed the current balance.
    if (withdrawVal > currentBalance) {
        println("Error: Insufficient funds! Withdrawal amount cannot exceed the current balance.")
        println("Updated Balance: " + formatAmount(currentBalance))
    } else {
        // Calculate the remaining balance and record the withdrawal.
        val newBalance = roundToCents(currentBalance - withdrawVal)
        val transaction = BankTransaction(
            account.accountName, account.accountNumber, LocalDate.now(), LocalTime.now(),
            "PHP", roundToCents(withdrawVal), "withdrawal", newBalance
        )

        if (saveTransaction(transaction)) {
            println("***")
            println("Account Name = ${account.accountName} Withdraw Amount = " + formatAmount(withdrawVal))
            println("Updated Balance: " + formatAmount(newBalance))
        }
    }

    return promptBackToMenu()
}

fun recordExchangeRate(): Boolean {
    println("Record Exchange Rate")
    for (i in currencyNames.indices) {
        println("\t[${i + 1}] ${currencyNames[i]}")
    }

    print("Select Foreign Currency: ")
    val currencyChoice = scanner.nextLine().trim().toIntOrNull()
    // Allow changes to foreign currency rates only; PHP remains the base currency.
    if (currencyChoice == null || currencyChoice !in 2..currencyNames.size) {
        println("Error: Select a valid foreign currency (2 to ${currencyNames.size}).")
        return promptBackToMenu()
    }
    // Convert the menu choice to the corresponding zero-based array index.
    val arrayIndex = currencyChoice - 1

    print("Exchange Rate (PHP for 1 unit of selected currency): ")
    val rateStr = scanner.nextLine().trim()
    val rate = parseAmount(rateStr)
    if (rate == null || rate <= 0.0) {
        println("Error: Exchange rate must be greater than zero.")
        return promptBackToMenu()
    }

    // Store custom rate (conversion is informational; bank ledger stays in PHP).
    exchangeRates[arrayIndex] = rate
    println("***")
    println("Select Foreign Currency = [$currencyChoice] Exchange Rate = $rateStr")

    return promptBackToMenu()
}

fun currencyExchange(): Boolean {
    var converting = true
    while (converting) {
        println("Foreign Currency Exchange")
        println("Source Currency Option:")
        for (i in currencyNames.indices) {
            println("\t[${i + 1}] ${currencyNames[i]}")
        }

        // Read and validate the source currency before converting the amount.
        print("Source Currency: ")
        val sourceChoice = scanner.nextLine().trim().toIntOrNull()
        if (sourceChoice == null || sourceChoice !in 1..currencyNames.size) {
            println("Error: Invalid source currency.")
            break
        }
        val sourceIndex = sourceChoice - 1

        print("Source Amount: ")
        val sourceAmount = parseAmount(scanner.nextLine())
        if (sourceAmount == null || sourceAmount <= 0.0) {
            println("Error: Source amount must be greater than zero.")
            break
        }

        println("Exchanged Currency Options:")
        for (i in currencyNames.indices) {
            println("\t[${i + 1}] ${currencyNames[i]}")
        }

        // Read and validate the destination currency.
        print("Exchange Currency: ")
        val targetChoice = scanner.nextLine().trim().toIntOrNull()
        if (targetChoice == null || targetChoice !in 1..currencyNames.size) {
            println("Error: Invalid target currency.")
            break
        }
        val targetIndex = targetChoice - 1

        // Conversion math: Source -> PHP Base -> Target Currency
        val amountInPHP = sourceAmount * exchangeRates[sourceIndex]
        val exchangedAmount = amountInPHP / exchangeRates[targetIndex]
        println("Exchange Amount: " + formatAmount(exchangedAmount))

        println("***")
        println("Source Currency = ${currencyNames[sourceIndex]} Source Amount = " + formatAmount(sourceAmount))

        // Repeat the conversion menu only when requested by the user.
        print("Convert another currency (Y/N)? ")
        val ans = scanner.nextLine().trim().uppercase()
        if (ans != "Y") {
            converting = false
        }
    }
    return promptBackToMenu()
}

fun showInterestAmount(): Boolean {
    println("Show Interest Amount")
    val account = selectAccount() ?: return promptBackToMenu()

    // Get active account balance
    val currentBalance = account.currentBalance
    println("Account Name: ${account.accountName}")
    println("Current Balance: " + formatAmount(currentBalance))
    println("Currency: PHP")
    println("Interest Rate: 5% per annum")

    print("Total Number of Days: ")
    val days = scanner.nextLine().trim().toIntOrNull()
    // Limit the interest preview to a valid number of days.
    if (days == null || days !in 1..3650) {
        println("Error: Enter a number of days between 1 and 3650.")
        return promptBackToMenu()
    }
    println("Total Number of Days: $days days")

    println("\nShow Interest Amount")
    println("Day\t|\tInterest\t|\tBalance")

    var runningBalance = currentBalance
    val annualRate = 0.05

    // Show compound daily interest; this is a preview and does not update the CSV.
    for (day in 1..days) {
        // Calculate daily interest from the running balance, including previous interest.
        val dailyInterest = runningBalance * (annualRate / 365.0)
        runningBalance += dailyInterest
        println("$day\t|\t${formatAmount(dailyInterest)}\t\t|\t${formatAmount(runningBalance)}")
    }

    return promptBackToMenu()
}

// The reports use the last completed calendar month, not the current partial month.
fun lastCompletedMonth(): YearMonth {
    return YearMonth.from(LocalDate.now()).minusMonths(1)
}

// Read the end-of-day balance for every day, carrying forward the previous balance.
fun calculateAverageDailyBalance(accountNumber: String, month: YearMonth): Double {
    // Sort the selected account history chronologically before calculating daily balances.
    val history = transactions.filter { it.accountNumber == accountNumber }
        .sortedWith(compareBy<BankTransaction> { it.date }.thenBy { it.time })

    var index = 0
    var balance = 0.0
    var balanceSum = 0.0
    var day = month.atDay(1)
    val lastDay = month.atEndOfMonth()

    // Process all transactions up to each day and carry the balance forward on inactive days.
    while (!day.isAfter(lastDay)) {
        while (index < history.size && !history[index].date.isAfter(day)) {
            balance = history[index].currentBalance
            index++
        }
        balanceSum += balance
        day = day.plusDays(1)
    }
    // Divide the accumulated daily balances by the total days in the month.
    return balanceSum / month.lengthOfMonth().toDouble()
}

//Report 1 - Banking Privilege Tiers (last month's ADB >= PHP 100,000).
fun createReport1(): BankReport {
    val month = lastCompletedMonth()
    val entries = mutableListOf<Pair<BankAccount, Double>>()

    // Include only accounts that meet the minimum average daily balance requirement.
    for (account in accounts.values) {
        val averageBalance = calculateAverageDailyBalance(account.accountNumber, month)
        if (averageBalance >= 100000.0) {
            entries.add(Pair(account, averageBalance))
        }
    }

    // Sort qualifying accounts by average daily balance, then by account name.
    val rows = entries.sortedWith(compareByDescending<Pair<BankAccount, Double>> { it.second }
        .thenBy { it.first.accountName }).map { (account, averageBalance) ->
        // Calculate account age in days and assign the corresponding privilege tier.
        val age = ChronoUnit.DAYS.between(account.openedOn, LocalDate.now()).coerceAtLeast(0)
        val tier = when {
            averageBalance >= 1000000.0 -> "Platinum"
            averageBalance >= 500000.0 -> "Gold"
            else -> "Silver"
        }
        listOf(account.accountName, age.toString(), formatReportAmount(account.currentBalance),
            formatReportAmount(averageBalance), tier)
    }

    return BankReport(
        "Report 1: Banking Privilege Tiers ($month)",
        "report1_banking_privilege_tiers.csv",
        listOf("AccountName", "AccountAge", "CurrentBalance", "AverageDailyBalance", "PrivilegeTier"),
        rows
    )
}

// Report 2 - Simple interest projected over the next 30 days at 5% p.a.
fun calculateExpectedInterest(balance: Double): Double {
    return balance * (0.05 / 365.0) * 30.0
}

fun createReport2(): BankReport {
    // Select accounts with at least PHP 10,000 and rank them by projected interest.
    val entries = accounts.values.filter { it.currentBalance >= 10000.0 }
        .map { Pair(it, calculateExpectedInterest(it.currentBalance)) }
        .sortedWith(compareByDescending<Pair<BankAccount, Double>> { it.second }
            .thenBy { it.first.accountName })

    val rows = entries.map { (account, interest) ->
        listOf(account.accountName, formatReportAmount(account.currentBalance),
            formatReportAmount(interest))
    }

    return BankReport(
        "Report 2: Interest Expense Projection",
        "report2_interest_expense_projection.csv",
        listOf("AccountName", "CurrentBalance", "ExpectedInterest"),
        rows
    )
}

// Report 3 - Calculate account activity and risk for each transaction day.
fun createReport3(): BankReport {
    val activities = linkedMapOf<Pair<String, LocalDate>, DailyActivity>()

    // Group transactions by account number and date to avoid combining different clients.
    for (transaction in transactions) {
        val key = Pair(transaction.accountNumber, transaction.date)
        val activity = activities.getOrPut(key) {
            DailyActivity(transaction.accountName, transaction.date)
        }

        // Accumulate daily deposit counts, deposit amounts, and withdrawal amounts.
        if (transaction.type == "deposit") {
            activity.numberOfDeposits++
            activity.totalDeposits += transaction.amount
        } else if (transaction.type == "withdrawal") {
            activity.totalWithdrawals += transaction.amount
        }
    }

    // Calculate turnover as a percentage of total daily deposits.
    val entries = activities.values.map { activity ->
        val turnover = if (activity.totalDeposits > 0.0) {
            activity.totalWithdrawals / activity.totalDeposits * 100.0
        } else {
            null  // Cannot divide by zero; show N/A in the report.
        }
        // Flag large withdrawals or turnover of at least 90 percent as suspicious.
        val risk = if (activity.totalWithdrawals >= 500000.0 ||
            (turnover != null && turnover >= 90.0)) "Suspicious" else "Normal"
        Triple(activity, turnover, risk)
    }.sortedWith(compareBy<Triple<DailyActivity, Double?, String>> { it.first.date }
        .thenBy { if (it.third == "Suspicious") 0 else 1 }
        .thenBy { it.first.accountName })

    // Format the calculated activity and risk values into report rows.
    val rows = entries.map { (activity, turnover, risk) ->
        listOf(
            activity.accountName,
            activity.date.format(dateFormat),
            formatReportAmount(activity.totalWithdrawals),
            activity.numberOfDeposits.toString(),
            formatReportAmount(activity.totalDeposits),
            if (turnover == null) "N/A" else formatReportAmount(turnover),
            risk
        )
    }

    return BankReport(
        "Report 3: Suspicious Client Behavior",
        "report3_suspicious_client_behavior.csv",
        listOf("AccountName", "Date", "TotalWithdrawalAmounts", "NumberOfDeposits",
            "TotalDepositAmounts", "TurnoverVelocity (%)", "RiskFlagLevel"),
        rows
    )
}

// Report 4 - Monthly Cash Flow, a custom report.
// Justification: Comparing deposits and withdrawals identifies accounts experiencing
// net cash outflow, which helps the bank monitor liquidity and customer activity.
fun createReport4(): BankReport {
    val month = lastCompletedMonth()
    val firstDay = month.atDay(1)
    val lastDay = month.atEndOfMonth()
    // Include only transactions within the last completed calendar month.
    val monthTransactions = transactions.filter {
        !it.date.isBefore(firstDay) && !it.date.isAfter(lastDay)
    }
    // Group monthly transactions by unique account number.
    val groups = monthTransactions.groupBy { it.accountNumber }

    val entries = groups.mapNotNull { (accountNumber, history) ->
        val account = accounts[accountNumber] ?: return@mapNotNull null
        // Compute total inflows, total outflows, and the difference for each account.
        val deposits = history.filter { it.type == "deposit" }.sumOf { it.amount }
        val withdrawals = history.filter { it.type == "withdrawal" }.sumOf { it.amount }
        val netFlow = deposits - withdrawals

        // End-of-month balance is the balance after the last transaction on or before month end.
        val monthEndBalance = transactions.filter {
            it.accountNumber == accountNumber && !it.date.isAfter(lastDay)
        }.maxWithOrNull(compareBy<BankTransaction> { it.date }.thenBy { it.time })
            ?.currentBalance ?: 0.0

        // Keep the net cash flow as a numeric sorting key before formatting the report.
        Pair(netFlow, listOf(account.accountName, account.accountNumber, month.toString(),
            formatReportAmount(deposits), formatReportAmount(withdrawals),
            formatReportAmount(netFlow), formatReportAmount(monthEndBalance), history.size.toString()))
    }.sortedByDescending { it.first }

    return BankReport(
        "Report 4: Monthly Cash Flow ($month)",
        "report4_monthly_cash_flow.csv",
        listOf("AccountName", "AccountNumber", "Month", "TotalDeposits", "TotalWithdrawals",
            "NetCashFlow", "EndOfMonthBalance", "TransactionCount"),
        entries.map { it.second }
    )
}

// Export properly quoted CSV rows with comma-formatted, 2-decimal amounts.
fun saveReport(report: BankReport): Boolean {
    // Save the report in the same directory as the transaction dataset.
    val parent = File(transactionFileName).absoluteFile.parentFile
    val file = File(parent, report.fileName)
    try {
        file.bufferedWriter(Charsets.UTF_8).use { writer ->
            // Write the headings followed by every report row using CSV escaping.
            writer.write(csvRow(report.columns))
            writer.newLine()
            for (row in report.rows) {
                writer.write(csvRow(row))
                writer.newLine()
            }
        }
        return true
    } catch (e: Exception) {
        println("Error exporting ${report.fileName}: ${e.message}")
        return false
    }
}

// Display a short, aligned report preview without changing the exported CSV.
fun printReportPreview(report: BankReport) {
    println("\n${report.title}")

    // Limit the CMD preview to the first two records; the CSV contains all records.
    val previewRows = report.rows.take(2)
    // Use the longest heading or displayed value to determine each column width.
    val widths = report.columns.mapIndexed { index, column ->
        maxOf(column.length, previewRows.maxOfOrNull { it[index].length } ?: 0)
    }
    // Identify text and identifier columns that should remain left-aligned.
    val textColumns = setOf("AccountName", "AccountNumber", "Date", "Month",
        "PrivilegeTier", "RiskFlagLevel")

    // Use the same column widths for headings and data to keep separators aligned.
    val separator = widths.joinToString("-+-") { "-".repeat(it) }
    println(report.columns.mapIndexed { index, column ->
        column.padEnd(widths[index])
    }.joinToString(" | "))
    println(separator)

    // Handle empty reports without attempting to display any records.
    if (previewRows.isEmpty()) {
        println("No matching records.")
    } else {
        for (row in previewRows) {
            // Pad text on the right and numerical values on the left to align separators.
            println(row.mapIndexed { index, value ->
                if (report.columns[index] in textColumns) {
                    value.padEnd(widths[index])
                } else {
                    value.padStart(widths[index])
                }
            }.joinToString(" | "))
        }
        println(separator)
    }
    // Show the total exported record count rather than the preview count.
    println("(${report.rows.size} rows exported to ${report.fileName})")
}

// Summary of the accounts, PHP transactions, and projected interest.
fun saveSummary(): Boolean {
    // Calculate aggregate deposits, withdrawals, and current account balances.
    val totalDeposits = transactions.filter { it.type == "deposit" }.sumOf { it.amount }
    val totalWithdrawals = transactions.filter { it.type == "withdrawal" }.sumOf { it.amount }
    val totalBalance = accounts.values.sumOf { it.currentBalance }

    // The interest expense matches the qualifying accounts in Report 2.
    val totalInterest = accounts.values.filter { it.currentBalance >= 10000.0 }
        .sumOf { calculateExpectedInterest(it.currentBalance) }

    // Build the JSON summary using numeric values without thousands separators.
    val json = """{
  "total_accounts": ${accounts.size},
  "total_deposits": ${formatAmount(totalDeposits)},
  "total_withdrawals": ${formatAmount(totalWithdrawals)},
  "total_balance": ${formatAmount(totalBalance)},
  "total_interest_expense": ${formatAmount(totalInterest)}
}
"""

    // Write the summary beside the source transaction file.
    val file = File(File(transactionFileName).absoluteFile.parentFile, "summary.json")
    try {
        file.writeText(json, Charsets.UTF_8)
        println("\nSummary Stats (summary.json):")
        println(json)
        return true
    } catch (e: Exception) {
        println("Error saving summary.json: ${e.message}")
        return false
    }
}

// Display the report submenu until the user returns to the main menu.
fun generateReports(): Boolean {
    var showMenu = true
    while (showMenu) {
        println("Generate Reports")
        println("\t[1] Load the file")
        println("\t[2] Generate Reports")
        println("\t[3] Back to Main Menu")
        print("Enter choice: ")
        val choice = scanner.nextLine().trim()

        when (choice) {
            "1" -> loadTransactions(true)
            "2" -> {
                // Require loaded PHP transactions before generating the reports.
                if (transactions.isEmpty()) {
                    println("No PHP transactions loaded. Load the CSV file first.\n")
                } else {
                    println("Generating reports...")
                    // Create all four reports using the current in-memory dataset.
                    val reports = listOf(createReport1(), createReport2(), createReport3(), createReport4())
                    for (report in reports) {
                        // Display a report preview only if the corresponding CSV export succeeds.
                        if (saveReport(report)) {
                            printReportPreview(report)
                        }
                    }
                    // Export the aggregate JSON summary after processing the individual reports.
                    saveSummary()
                    println("Outputs saved beside ${File(transactionFileName).name}.\n")
                }
            }
            "3" -> showMenu = false
            else -> println("Invalid selection. Please choose options 1 to 3.\n")
        }
    }
    return true
}