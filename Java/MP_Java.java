/********************
Last names: Cayanan, Gildore, Go, Rodriguez
Language: Java
Paradigm(s): Object-Oriented, Imperative
********************/

import java.io.BufferedReader;
import java.io.IOException;
import java.io.RandomAccessFile;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.YearMonth;
import java.time.format.DateTimeFormatter;
import java.time.format.DateTimeParseException;
import java.time.format.ResolverStyle;
import java.time.format.TextStyle;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.NoSuchElementException;
import java.util.Scanner;
import java.util.stream.Collectors;

/**
 * MCO2 - Banking Deposit and Withdrawal Reports.
 *
 * Run (one command):   java Main.java [optional as-of date, yyyy-MM-dd]
 * Requires Java 17+ and bank_transactions.csv in the working directory.
 */
public class MP_Java {

    // =====================================================================
    // CONSTANTS
    // =====================================================================

    private static final Scanner scanner = new Scanner(System.in);

    private static final String DEFAULT_CURRENCY = "PHP";
    private static final int MAX_NAME_ATTEMPTS = 3;

    // REQ-0001: account names are "First name Last name" (two or more words, e.g. "Juan Dela Cruz").
    private static final String NAME_TEMPLATE = "First Name Last Name";
    private static final String NAME_EXAMPLE = "Juan Dela Cruz";
    private static final String NAME_WORD = "\\p{L}[\\p{L}.'-]*";
    private static final String NAME_PATTERN = NAME_WORD + "( " + NAME_WORD + ")+";

    private static final BigDecimal MIN_AMOUNT = new BigDecimal("0.01");
    private static final BigDecimal MAX_AMOUNT = new BigDecimal("1000000000.00");
    private static final BigDecimal MIN_INITIAL_DEPOSIT = new BigDecimal("5000.00");   // REQ-0001

    // Data files. The MCO2 document spells the file "bank_transations.csv"; both spellings are accepted.
    private static final Path DATA_FILE = Path.of("bank_transactions.csv");
    private static final Path SPEC_DATA_FILE = Path.of("bank_transations.csv");
    private static final String CSV_EOL = "\r\n";
    private static final String[] CSV_COLUMNS = {
        "account_name", "account_number", "date", "time", "currency", "amount", "type", "current_balance"
    };
    private static final int COL_NAME = 0, COL_NUMBER = 1, COL_DATE = 2, COL_TIME = 3,
                             COL_CURRENCY = 4, COL_AMOUNT = 5, COL_TYPE = 6, COL_BALANCE = 7;
    private static final long ACCOUNT_NUMBER_BASE = 1_092_000_000L;   // used only when the file has no accounts yet
    private static final long MAX_ACCOUNT_NUMBER = 9_999_999_999L;    // 10 digits

    // STRICT resolving rejects impossible dates such as 31/02/2026 instead of silently adjusting them.
    private static final DateTimeFormatter INPUT_DATE_FORMAT =
            DateTimeFormatter.ofPattern("d/M/uuuu").withResolverStyle(ResolverStyle.STRICT);
    private static final DateTimeFormatter INPUT_TIME_FORMAT =
            DateTimeFormatter.ofPattern("H:mm:ss").withResolverStyle(ResolverStyle.STRICT);
    private static final DateTimeFormatter OUTPUT_DATE_FORMAT = DateTimeFormatter.ofPattern("dd/MM/uuuu");  // REQ-0002
    private static final DateTimeFormatter OUTPUT_TIME_FORMAT = DateTimeFormatter.ofPattern("HH:mm:ss");    // REQ-0002

    // Report parameters (REQ-0006 to REQ-0009)
    private static final BigDecimal PRIVILEGE_MIN_ADB = new BigDecimal("100000.00");
    private static final BigDecimal GOLD_MIN_ADB = new BigDecimal("500000.00");
    private static final BigDecimal PLATINUM_MIN_ADB = new BigDecimal("1000000.00");
    private static final BigDecimal INTEREST_MIN_BALANCE = new BigDecimal("10000.00");
    private static final BigDecimal ANNUAL_INTEREST_RATE = new BigDecimal("0.05");
    private static final int DAYS_IN_YEAR = 365;
    private static final int INTEREST_DAYS = 30;
    private static final BigDecimal SUSPICIOUS_WITHDRAWAL = new BigDecimal("500000.00");
    private static final BigDecimal SUSPICIOUS_TURNOVER = new BigDecimal("90.00");
    private static final BigDecimal RETENTION_RISK_CHANGE = new BigDecimal("-20.00");
    private static final BigDecimal GROWING_CHANGE = new BigDecimal("20.00");
    private static final int PREVIEW_ROWS = 2;

    private static final String REPORT1_FILE = "report1_banking_privilege_tiers.csv";
    private static final String REPORT2_FILE = "report2_interest_expense_projection.csv";
    private static final String REPORT3_FILE = "report3_suspicious_client_behavior.csv";
    private static final String REPORT4_FILE = "report4_monthly_cash_flow_retention.csv";
    private static final String SUMMARY_FILE = "summary.json";
    private static final String VALIDATION_LOG_FILE = "data_validation_log.txt";

    // REQ-0009: justification for the custom report.
    private static final String REPORT4_JUSTIFICATION =
            "Shows each client's deposits, withdrawals and balance change for the month so the bank can spot "
          + "accounts that are being drained (attrition / liquidity risk) before they close.";

    // Currency exchange data carried over from MCO1
    private static final String[] CODES = {"PHP", "USD", "JPY", "GBP", "EUR", "CNY"};
    private static final String[] NAMES = {
        "Philippine Peso", "United States Dollar", "Japanese Yen",
        "British Pound Sterling", "Euro", "Chinese Yuan Renminni"
    };
    private static final BigDecimal[] exchangeRates = {
        new BigDecimal("1.00"),
        new BigDecimal("62.00"),
        new BigDecimal("0.40"),
        new BigDecimal("84.00"),
        new BigDecimal("72.00"),
        new BigDecimal("9.00")
    };

    // In-memory view of every account, keyed by account number. The CSV file stays the source of truth.
    private static final Map<String, Account> accounts = new LinkedHashMap<>();
    private static long highestAccountNumber = -1;     // highest account number found in the file (-1 = none)
    private static LocalDate asOfOverride = null;      // optional command-line override of the report "today"

    // =====================================================================
    // DATA TYPES
    // =====================================================================

    private enum TxType {
        DEPOSIT("deposit"),
        WITHDRAWAL("withdrawal");

        private final String csvValue;

        TxType(String csvValue) {
            this.csvValue = csvValue;
        }

        static TxType fromText(String text) {
            String value = text.trim().toLowerCase(Locale.ROOT);
            if (value.equals("deposit")) {
                return DEPOSIT;
            }
            if (value.equals("withdrawal") || value.equals("withdraw")) {
                return WITHDRAWAL;
            }
            return null;
        }
    }

    /** One cleaned row of the transactions file (REQ-0005: typed money and date fields). */
    private record Transaction(String accountName, String accountNumber, LocalDateTime timestamp,
                               TxType type, BigDecimal amount, BigDecimal balance) { }

    /** A bank account as tracked while the program is running. */
    private static final class Account {
        private final String number;
        private final String name;
        private BigDecimal balance = BigDecimal.ZERO;
        private LocalDateTime lastActivity = null;

        Account(String number, String name) {
            this.number = number;
            this.name = name;
        }

        /** Takes the transaction's balance unless the account already has a newer one. */
        void apply(Transaction t) {
            if (lastActivity == null || !t.timestamp().isBefore(lastActivity)) {
                balance = t.balance();
                lastActivity = t.timestamp();
            }
        }
    }

    /** REQ-0004: counters and error details collected while the file is read. */
    private static final class LoadSummary {
        private int rowsRead = 0;
        private int nonPhpRows = 0;
        private int rejectedRows = 0;
        private long highestAccountNumber = -1;
        private final Map<String, Integer> errorCounts = new LinkedHashMap<>();
        private final List<String> errorDetails = new ArrayList<>();

        void reject(int lineNumber, String category, String detail) {
            rejectedRows++;
            errorCounts.merge(category, 1, Integer::sum);
            errorDetails.add("Line " + lineNumber + ": " + category + " - " + detail);
        }

        int keptRows() {
            return rowsRead - nonPhpRows - rejectedRows;
        }
    }

    private record Dataset(Path source, List<Transaction> transactions, LoadSummary summary) { }

    /** A report ready to print and export; every cell is already formatted. */
    private record Table(String[] headers, List<String[]> rows) { }

    private record InterestRow(String name, BigDecimal balance, BigDecimal interest) { }

    // =====================================================================
    // MAIN PROGRAM
    // =====================================================================

    public static void main(String[] args) {
        Locale.setDefault(Locale.US);
        readArguments(args);
        loadAccounts();

        try {
            do {
                int choice = executeMainMenu();

                switch (choice) {
                    case 1:
                        registerAccount();
                        break;
                    case 2:
                        processDeposit();
                        break;
                    case 3:
                        processWithdraw();
                        break;
                    case 4:
                        calculateCurrencyExchange();
                        break;
                    case 5:
                        recordExchangeRate();
                        break;
                    case 6:
                        showInterestAmount();
                        break;
                    case 7:
                        generateReports();
                        break;
                    default:
                        break;
                }
            } while (askAnotherTransaction());
        } catch (NoSuchElementException e) {
            System.out.println("\nInput ended. Exiting program.");
        } finally {
            scanner.close();
        }
    }

    private static void readArguments(String[] args) {
        if (args.length == 0) {
            return;
        }
        try {
            asOfOverride = LocalDate.parse(args[0]);
        } catch (DateTimeParseException e) {
            System.out.println("Ignoring argument '" + args[0] + "': expected an as-of date as yyyy-MM-dd.");
        }
    }

    private static int executeMainMenu() {
        System.out.println("Select Transaction:");
        System.out.println("[1] Register Account");
        System.out.println("[2] Deposit Amount");
        System.out.println("[3] Withdraw Amount");
        System.out.println("[4] Currency Exchange");
        System.out.println("[5] Record Exchange Rates");
        System.out.println("[6] Show Interest Amount");
        System.out.println("[7] Generate Reports");

        int choice = readInt("\nChoice: ", 1, 7);
        printFeedback("Choice = " + choice);
        return choice;
    }

    private static boolean askAnotherTransaction() {
        if (readYesNo("Perform another transaction? (Y/N): ")) {
            System.out.println();
            return true;
        }
        System.out.println("\nThank you. Goodbye!");
        return false;
    }

    // =====================================================================
    // REQ-0001 / REQ-0002: ACCOUNTS AND TRANSACTIONS
    // =====================================================================

    private static void registerAccount() {
        do {
            System.out.println("Register Account");
            if (!registerOnce()) {
                return;
            }
        } while (readYesNo("Register another account? (Y/N): "));
        printSeparator();
    }

    private static boolean registerOnce() {
        String name = readNewAccountName();
        BigDecimal initialDeposit = readAmount("Initial Deposit: ", MIN_INITIAL_DEPOSIT, MAX_AMOUNT,
                String.format("Amount exceeds limit. Maximum allowed is %.2f.", MAX_AMOUNT));

        String number = nextAccountNumber();
        if (number == null) {
            printFeedback("Registration not possible: no more 10-digit account numbers are available.");
            return false;
        }

        // The opening deposit is stored as the account's first transaction (balance = initial deposit).
        Transaction opening = new Transaction(name, number, LocalDateTime.now().withNano(0),
                TxType.DEPOSIT, initialDeposit, initialDeposit);
        try {
            appendCsvRow(toCsvRow(opening));
        } catch (IOException e) {
            printFeedback("Unable to save the account to " + dataFile().getFileName()
                    + " (" + e.getMessage() + "). No changes were made.");
            return false;
        }

        Account account = new Account(number, name);
        account.apply(opening);
        accounts.put(number, account);
        highestAccountNumber = Long.parseLong(number);

        System.out.println("Account created successfully!");
        System.out.println("Account Number: " + number);
        return true;
    }

    /** REQ-0001: the next number after the highest existing account number in the file. */
    private static String nextAccountNumber() {
        long next = (highestAccountNumber < 0 ? ACCOUNT_NUMBER_BASE : highestAccountNumber) + 1;
        return next > MAX_ACCOUNT_NUMBER ? null : String.format("%010d", next);
    }

    private static void processDeposit() {
        do {
            if (!depositOnce()) {
                return;
            }
        } while (readYesNo("Deposit another amount? (Y/N): "));
        printSeparator();
    }

    private static boolean depositOnce() {
        System.out.println("Deposit Amount");
        Account account = readVerifiedAccount();
        if (account == null) {
            return false;
        }
        System.out.printf("Current Balance: %.2f\n", account.balance);
        System.out.println("Currency: " + DEFAULT_CURRENCY + "\n");

        BigDecimal maxDeposit = MAX_AMOUNT.subtract(account.balance);
        if (maxDeposit.compareTo(MIN_AMOUNT) < 0) {
            printFeedback("Deposit not possible: the account has reached the maximum balance.");
            return false;
        }

        BigDecimal amount = readAmount("Deposit Amount: ", MIN_AMOUNT, maxDeposit,
                String.format("Deposit exceeds the maximum balance. Maximum deposit allowed is %.2f.", maxDeposit));
        BigDecimal updatedBalance = saveTransaction(account, TxType.DEPOSIT, amount);
        if (updatedBalance == null) {
            return false;
        }
        System.out.printf("Updated Balance: %.2f\n", updatedBalance);
        return true;
    }

    private static void processWithdraw() {
        do {
            if (!withdrawOnce()) {
                return;
            }
        } while (readYesNo("Withdraw another amount? (Y/N): "));
        printSeparator();
    }

    private static boolean withdrawOnce() {
        System.out.println("Withdraw Amount");
        Account account = readVerifiedAccount();
        if (account == null) {
            return false;
        }
        System.out.printf("Current Balance: %.2f\n", account.balance);
        System.out.println("Currency: " + DEFAULT_CURRENCY + "\n");

        if (account.balance.compareTo(MIN_AMOUNT) < 0) {
            printFeedback("Withdrawal not possible: insufficient balance.");
            return false;
        }

        BigDecimal amount = readAmount("Withdraw Amount: ", MIN_AMOUNT, account.balance,
                String.format("Insufficient balance. Maximum withdrawal allowed is %.2f.", account.balance));
        BigDecimal updatedBalance = saveTransaction(account, TxType.WITHDRAWAL, amount);
        if (updatedBalance == null) {
            return false;
        }
        System.out.printf("Updated Balance: %.2f\n", updatedBalance);
        return true;
    }

    /**
     * REQ-0002: appends the transaction to the CSV file. CurrentBalance = previous balance
     * minus the amount (withdrawal) or plus the amount (deposit). Returns the new balance,
     * or null when the file could not be written (nothing is changed in that case).
     */
    private static BigDecimal saveTransaction(Account account, TxType type, BigDecimal amount) {
        BigDecimal newBalance = (type == TxType.DEPOSIT)
                ? account.balance.add(amount)
                : account.balance.subtract(amount);
        Transaction transaction = new Transaction(account.name, account.number, timestampFor(account),
                type, amount, newBalance);
        try {
            appendCsvRow(toCsvRow(transaction));
        } catch (IOException e) {
            printFeedback("Unable to save the transaction to " + dataFile().getFileName()
                    + " (" + e.getMessage() + "). No changes were made.");
            return null;
        }
        account.apply(transaction);
        return newBalance;
    }

    /** Current time, but never earlier than the account's last recorded activity, so its history stays in order. */
    private static LocalDateTime timestampFor(Account account) {
        LocalDateTime now = LocalDateTime.now().withNano(0);
        return (account.lastActivity != null && now.isBefore(account.lastActivity)) ? account.lastActivity : now;
    }

    private static String toCsvRow(Transaction t) {
        return String.join(",",
                csvField(t.accountName()),
                t.accountNumber(),
                t.timestamp().format(OUTPUT_DATE_FORMAT),
                t.timestamp().format(OUTPUT_TIME_FORMAT),
                DEFAULT_CURRENCY,
                t.amount().toPlainString(),
                t.type().csvValue,
                t.balance().toPlainString());
    }

    private static void appendCsvRow(String row) throws IOException {
        Path file = dataFile();
        StringBuilder text = new StringBuilder();
        if (!Files.exists(file) || Files.size(file) == 0) {
            text.append(String.join(",", CSV_COLUMNS)).append(CSV_EOL);
        } else if (!endsWithNewline(file)) {
            text.append(CSV_EOL);
        }
        text.append(row).append(CSV_EOL);
        Files.writeString(file, text, StandardCharsets.UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND);
    }

    private static boolean endsWithNewline(Path file) throws IOException {
        try (RandomAccessFile raf = new RandomAccessFile(file.toFile(), "r")) {
            raf.seek(raf.length() - 1);
            int last = raf.read();
            return last == '\n' || last == '\r';
        }
    }

    // =====================================================================
    // ACCOUNT LOOKUP
    // =====================================================================

    /** Builds the in-memory account list from the file when the program starts. */
    private static void loadAccounts() {
        Path file = dataFile();
        if (!Files.exists(file)) {
            System.out.println("Note: " + file.getFileName() + " was not found. It will be created when the first account is registered.\n");
            return;
        }
        try {
            Dataset dataset = loadDataset(file);
            for (Transaction t : dataset.transactions()) {
                accounts.computeIfAbsent(t.accountNumber(), n -> new Account(n, t.accountName())).apply(t);
            }
            highestAccountNumber = dataset.summary().highestAccountNumber;
        } catch (IOException e) {
            System.out.println("Warning: could not read " + file.getFileName() + " (" + e.getMessage() + ").\n");
        }
    }

    /** Asks for an existing account name (up to MAX_NAME_ATTEMPTS tries) and returns that account. */
    private static Account readVerifiedAccount() {
        if (accounts.isEmpty()) {
            printFeedback("No account exists yet. Please select [1] Register Account first.");
            return null;
        }
        for (int attempt = 1; attempt <= MAX_NAME_ATTEMPTS; attempt++) {
            System.out.print("Account Name: ");
            Account account = findAccountByName(toLookupName(readLine()));
            if (account != null) {
                return account;
            }
            int remaining = MAX_NAME_ATTEMPTS - attempt;
            if (remaining > 0) {
                System.out.printf("Account name not found. %d attempt(s) left.\n", remaining);
            }
        }
        printFeedback("Too many failed attempts. Returning to the main menu.");
        return null;
    }

    private static Account findAccountByName(String name) {
        for (Account account : accounts.values()) {
            if (account.name.equalsIgnoreCase(name)) {
                return account;
            }
        }
        return null;
    }

    private static String normalizeName(String name) {
        return name.trim().replaceAll("\\s+", " ");
    }

    /** Lookups also accept the "Last Name, First Name" form shown in the sample output. */
    private static String toLookupName(String input) {
        String name = normalizeName(input);
        int comma = name.indexOf(',');
        if (comma >= 0) {
            name = normalizeName(name.substring(comma + 1) + " " + name.substring(0, comma));
        }
        return name;
    }

    // =====================================================================
    // MCO1 MODULES: CURRENCY EXCHANGE, EXCHANGE RATES, INTEREST
    // =====================================================================

    private static void recordExchangeRate() {
        System.out.println("Record Exchange Rate\n");
        for (int i = 0; i < CODES.length; i++) {
            System.out.printf("[%d] %s (%s)\n", i + 1, NAMES[i], CODES[i]);
        }
        System.out.println();

        int currencyChoice = readInt("Select Foreign Currency: ", 1, CODES.length);

        if (currencyChoice == 1) {
            printFeedback(String.format(
                    "Select Foreign Currency = [%d]\nExchange Rate = %.2f\n(PHP is the base currency; its rate is fixed.)",
                    currencyChoice, exchangeRates[0]));
            return;
        }

        BigDecimal exchangeRate = readAmount("Exchange Rate: ", MIN_AMOUNT, MAX_AMOUNT,
                String.format("Exchange rate is too large. Maximum allowed is %.2f.", MAX_AMOUNT));
        exchangeRates[currencyChoice - 1] = exchangeRate;

        printFeedback(String.format("Select Foreign Currency = [%d]\nExchange Rate = %.2f",
                currencyChoice, exchangeRate));
    }

    private static void calculateCurrencyExchange() {
        System.out.println("Foreign Currency Exchange");

        BigDecimal sourceAmount = readAmount("Source Amount (PHP): ", MIN_AMOUNT, MAX_AMOUNT,
                String.format("Amount exceeds limit. Maximum allowed is %.2f.", MAX_AMOUNT));

        System.out.println("\nExchanged Currency");
        for (int i = 0; i < CODES.length; i++) {
            BigDecimal converted = sourceAmount.multiply(exchangeRates[i])
                                               .setScale(2, RoundingMode.HALF_UP);
            System.out.printf("[%d] %s (%s) = %.2f\n", i + 1, NAMES[i], CODES[i], converted);
        }

        printFeedback(String.format("Source Currency = Philippine Peso (PHP)\nSource Amount (PHP) = %.2f",
                sourceAmount));
    }

    private static void showInterestAmount() {
        System.out.println("Show Interest Amount");
        Account account = readVerifiedAccount();
        if (account == null) {
            return;
        }
        BigDecimal dailyInterest = account.balance.multiply(ANNUAL_INTEREST_RATE)
                .divide(BigDecimal.valueOf(DAYS_IN_YEAR), 4, RoundingMode.HALF_UP);

        System.out.printf("Current Balance: %.2f\n", account.balance);
        System.out.println("Currency: " + DEFAULT_CURRENCY);
        System.out.printf("Annual Interest Rate: %.2f%%\n", ANNUAL_INTEREST_RATE.multiply(BigDecimal.valueOf(100)));
        System.out.printf("Daily Interest: %.4f\n", dailyInterest);
        System.out.printf("Expected Interest after %d days: %.2f\n",
                INTEREST_DAYS, expectedInterest(account.balance, INTEREST_DAYS));
        printSeparator();
    }

    /** Daily Interest = Balance x (Annual Rate / 365), accumulated over the given days and rounded once. */
    private static BigDecimal expectedInterest(BigDecimal balance, int days) {
        return balance.multiply(ANNUAL_INTEREST_RATE)
                      .multiply(BigDecimal.valueOf(days))
                      .divide(BigDecimal.valueOf(DAYS_IN_YEAR), 2, RoundingMode.HALF_UP);
    }

    // =====================================================================
    // REQ-0003 to REQ-0005: DATA INGESTION (read, validate, clean)
    // =====================================================================

    private static Path dataFile() {
        if (!Files.exists(DATA_FILE) && Files.exists(SPEC_DATA_FILE)) {
            return SPEC_DATA_FILE;
        }
        return DATA_FILE;
    }

    /** Reads the CSV, keeps only valid PHP rows and records every problem found along the way. */
    private static Dataset loadDataset(Path file) throws IOException {
        LoadSummary summary = new LoadSummary();
        List<Transaction> cleaned = new ArrayList<>();

        try (BufferedReader reader = Files.newBufferedReader(file, StandardCharsets.UTF_8)) {
            String headerLine = reader.readLine();
            if (headerLine == null) {
                return new Dataset(file, cleaned, summary);
            }
            List<String> header = splitCsvLine(headerLine.replace("\uFEFF", ""));
            int[] columnIndex = locateColumns(header);

            int lineNumber = 1;
            String line;
            while ((line = reader.readLine()) != null) {
                lineNumber++;
                if (line.isBlank()) {
                    continue;
                }
                summary.rowsRead++;
                Transaction transaction = cleanRow(splitCsvLine(line), header.size(), columnIndex, lineNumber, summary);
                if (transaction != null) {
                    cleaned.add(transaction);
                }
            }
        }
        return new Dataset(file, cleaned, summary);
    }

    private static int[] locateColumns(List<String> header) throws IOException {
        int[] index = new int[CSV_COLUMNS.length];
        for (int c = 0; c < CSV_COLUMNS.length; c++) {
            index[c] = -1;
            for (int h = 0; h < header.size(); h++) {
                if (header.get(h).trim().equalsIgnoreCase(CSV_COLUMNS[c])) {
                    index[c] = h;
                }
            }
            if (index[c] < 0) {
                throw new IOException("the header has no '" + CSV_COLUMNS[c] + "' column");
            }
        }
        return index;
    }

    /** Validates and converts one row. Returns null if the row is rejected or is not in PHP. */
    private static Transaction cleanRow(List<String> fields, int columnCount, int[] index,
                                        int lineNumber, LoadSummary summary) {
        if (fields.size() != columnCount) {
            summary.reject(lineNumber, "Malformed row",
                    "expected " + columnCount + " columns but found " + fields.size());
            return null;
        }

        String number = fields.get(index[COL_NUMBER]).trim();
        if (number.matches("\\d{10}")) {
            summary.highestAccountNumber = Math.max(summary.highestAccountNumber, Long.parseLong(number));
        }

        String[] value = new String[CSV_COLUMNS.length];
        for (int c = 0; c < value.length; c++) {
            value[c] = fields.get(index[c]).trim();
            if (value[c].isEmpty()) {
                summary.reject(lineNumber, "Missing value", "'" + CSV_COLUMNS[c] + "' is empty");
                return null;
            }
        }

        // REQ-0003: Philippine pesos only; other currencies are excluded, not treated as errors.
        if (!DEFAULT_CURRENCY.equalsIgnoreCase(value[COL_CURRENCY])) {
            summary.nonPhpRows++;
            return null;
        }
        if (!number.matches("\\d{10}")) {
            summary.reject(lineNumber, "Invalid account number", "'" + number + "'");
            return null;
        }

        LocalDate date;
        LocalTime time;
        try {
            date = LocalDate.parse(value[COL_DATE], INPUT_DATE_FORMAT);
        } catch (DateTimeParseException e) {
            summary.reject(lineNumber, "Invalid date", "'" + value[COL_DATE] + "'");
            return null;
        }
        try {
            time = LocalTime.parse(value[COL_TIME], INPUT_TIME_FORMAT);
        } catch (DateTimeParseException e) {
            summary.reject(lineNumber, "Invalid time", "'" + value[COL_TIME] + "'");
            return null;
        }

        BigDecimal amount = parseMoney(value[COL_AMOUNT]);
        if (amount == null || amount.signum() <= 0) {
            summary.reject(lineNumber, "Invalid amount", "'" + value[COL_AMOUNT] + "'");
            return null;
        }
        BigDecimal balance = parseMoney(value[COL_BALANCE]);
        if (balance == null) {
            summary.reject(lineNumber, "Invalid balance", "'" + value[COL_BALANCE] + "'");
            return null;
        }
        TxType type = TxType.fromText(value[COL_TYPE]);
        if (type == null) {
            summary.reject(lineNumber, "Invalid transaction type", "'" + value[COL_TYPE] + "'");
            return null;
        }

        return new Transaction(normalizeName(value[COL_NAME]), number, date.atTime(time), type, amount, balance);
    }

    /** Converts a money field to a 2-decimal BigDecimal; thousands separators are tolerated. Null if not a number. */
    private static BigDecimal parseMoney(String text) {
        String digits = text.replace(",", "");
        if (!digits.matches("\\d+(\\.\\d+)?")) {
            return null;
        }
        return new BigDecimal(digits).setScale(2, RoundingMode.HALF_UP);
    }

    private static List<String> splitCsvLine(String line) {
        List<String> fields = new ArrayList<>();
        StringBuilder current = new StringBuilder();
        boolean quoted = false;
        for (int i = 0; i < line.length(); i++) {
            char c = line.charAt(i);
            if (quoted) {
                if (c == '"' && i + 1 < line.length() && line.charAt(i + 1) == '"') {
                    current.append('"');
                    i++;
                } else if (c == '"') {
                    quoted = false;
                } else {
                    current.append(c);
                }
            } else if (c == '"') {
                quoted = true;
            } else if (c == ',') {
                fields.add(current.toString());
                current.setLength(0);
            } else {
                current.append(c);
            }
        }
        fields.add(current.toString());
        return fields;
    }

    private static String csvField(String value) {
        if (value.contains(",") || value.contains("\"") || value.contains("\n") || value.contains("\r")) {
            return "\"" + value.replace("\"", "\"\"") + "\"";
        }
        return value;
    }

    private static String describeErrors(Map<String, Integer> errorCounts) {
        return errorCounts.entrySet().stream()
                .map(entry -> entry.getKey() + ": " + entry.getValue())
                .collect(Collectors.joining(", "));
    }

    private static void writeValidationLog(Dataset dataset) throws IOException {
        LoadSummary s = dataset.summary();
        StringBuilder log = new StringBuilder();
        log.append("Data validation log\n");
        log.append("Source file: ").append(dataset.source().getFileName()).append('\n');
        log.append("Generated: ").append(LocalDateTime.now().withNano(0).format(
                DateTimeFormatter.ofPattern("dd/MM/uuuu HH:mm:ss"))).append('\n');
        log.append(String.format("Total data rows read: %,d\n", s.rowsRead));
        log.append(String.format("Rows excluded (not %s currency): %,d\n", DEFAULT_CURRENCY, s.nonPhpRows));
        log.append(String.format("Rows rejected (errors): %,d\n", s.rejectedRows));
        log.append(String.format("Rows kept for the reports: %,d\n", s.keptRows()));
        log.append("Errors by type: ").append(s.errorCounts.isEmpty() ? "none" : describeErrors(s.errorCounts)).append('\n');
        if (!s.errorDetails.isEmpty()) {
            log.append("\nRejected rows:\n");
            s.errorDetails.forEach(detail -> log.append(detail).append('\n'));
        }
        Files.writeString(Path.of(VALIDATION_LOG_FILE), log, StandardCharsets.UTF_8);
    }

    // =====================================================================
    // REQ-0006 to REQ-0010: REPORT GENERATION
    // =====================================================================

    private static void generateReports() {
        Dataset dataset = null;
        while (true) {
            System.out.println("Generate Reports");
            System.out.println("[1] Load the file");
            System.out.println("[2] Generate Reports");
            int choice = readInt("Enter choice: ", 1, 2);

            if (choice == 1) {
                Dataset loaded = loadForReports();
                if (loaded != null) {
                    dataset = loaded;
                }
            } else if (dataset == null) {
                System.out.println("No dataset loaded yet. Please select [1] Load the file first.");
            } else {
                runReports(dataset);
                return;
            }
            System.out.println();
        }
    }

    /** Menu option 1: reads and cleans the file, then reports the row counts and any errors found. */
    private static Dataset loadForReports() {
        Path file = dataFile();
        try {
            Dataset dataset = loadDataset(file);
            LoadSummary s = dataset.summary();
            System.out.printf("Processing dataset... (%,d rows loaded, %,d filtered for %s currency)\n",
                    s.rowsRead, s.keptRows(), DEFAULT_CURRENCY);

            if (s.nonPhpRows > 0) {
                System.out.printf("Excluded %,d row(s) in other currencies.\n", s.nonPhpRows);
            }
            if (s.rejectedRows == 0) {
                System.out.println("Validation: no parse errors or missing values detected.");
            } else {
                System.out.printf("Validation: %,d row(s) rejected (%s).\n", s.rejectedRows, describeErrors(s.errorCounts));
            }
            writeValidationLog(dataset);
            System.out.println("Validation log saved to " + VALIDATION_LOG_FILE + ".");
            return dataset;
        } catch (IOException e) {
            System.out.println("Unable to load " + file + ": "
                    + (e instanceof java.nio.file.NoSuchFileException ? "file not found" : e.getMessage()) + ".");
            return null;
        }
    }

    /** Menu option 2: builds the four reports and summary.json from the loaded dataset. */
    private static void runReports(Dataset dataset) {
        List<Transaction> transactions = dataset.transactions();
        if (transactions.isEmpty()) {
            System.out.println("The dataset has no valid " + DEFAULT_CURRENCY + " transactions. Nothing to report.");
            return;
        }

        // "Today" for the reports is the newest transaction date (or the optional argument), so results can be reproduced.
        LocalDate asOf = (asOfOverride != null) ? asOfOverride
                : transactions.stream().map(t -> t.timestamp().toLocalDate()).max(Comparator.naturalOrder()).get();
        YearMonth lastMonth = YearMonth.from(asOf).minusMonths(1);
        Map<String, List<Transaction>> history = groupByAccount(transactions);

        System.out.println("Generating reports...");
        System.out.println("Outputs saved to individual files...");
        System.out.printf("Reporting period: %s %d (data as of %s)\n\n",
                lastMonth.getMonth().getDisplayName(TextStyle.FULL, Locale.US), lastMonth.getYear(),
                asOf.format(OUTPUT_DATE_FORMAT));

        try {
            emitReport("Report 1: Banking Privilege Tiers", REPORT1_FILE,
                    buildPrivilegeTiers(history, lastMonth, asOf));

            List<InterestRow> interestRows = projectInterest(history);
            emitReport("Report 2: Interest Expense Projection", REPORT2_FILE, interestTable(interestRows));

            emitReport("Report 3: Suspicious Client Behavior", REPORT3_FILE,
                    buildSuspiciousBehavior(transactions));

            System.out.println("Report 4 purpose: " + REPORT4_JUSTIFICATION);
            emitReport("Report 4: Monthly Cash Flow & Retention Watch", REPORT4_FILE,
                    buildCashFlow(history, lastMonth));

            writeSummary(history, transactions, interestRows);
            printSeparator();
        } catch (IOException e) {
            System.out.println("Unable to save a report file: " + e.getMessage());
        }
    }

    private static Map<String, List<Transaction>> groupByAccount(List<Transaction> transactions) {
        // sorted() is stable, so rows with the same timestamp keep their order in the file.
        return transactions.stream()
                .sorted(Comparator.comparing(Transaction::timestamp))
                .collect(Collectors.groupingBy(Transaction::accountNumber, LinkedHashMap::new, Collectors.toList()));
    }

    /** End-of-day balance for each day from..to; the balance carries forward on days without activity. */
    private static List<BigDecimal> endOfDayBalances(List<Transaction> history, LocalDate from, LocalDate to) {
        List<BigDecimal> balances = new ArrayList<>();
        BigDecimal running = BigDecimal.ZERO;
        int next = 0;
        for (LocalDate day = from; !day.isAfter(to); day = day.plusDays(1)) {
            while (next < history.size() && !history.get(next).timestamp().toLocalDate().isAfter(day)) {
                running = history.get(next).balance();
                next++;
            }
            balances.add(running);
        }
        return balances;
    }

    private static BigDecimal balanceOnOrBefore(List<Transaction> history, LocalDate day) {
        BigDecimal balance = BigDecimal.ZERO;
        for (Transaction t : history) {
            if (t.timestamp().toLocalDate().isAfter(day)) {
                break;
            }
            balance = t.balance();
        }
        return balance;
    }

    private static Transaction latest(List<Transaction> history) {
        return history.get(history.size() - 1);
    }

    // ---- Report 1: Banking Privilege Tiers (REQ-0006) ----

    private static Table buildPrivilegeTiers(Map<String, List<Transaction>> history, YearMonth month, LocalDate asOf) {
        record Row(String name, long age, BigDecimal balance, BigDecimal averageDailyBalance, String tier) { }

        List<Row> rows = new ArrayList<>();
        for (List<Transaction> account : history.values()) {
            BigDecimal sum = endOfDayBalances(account, month.atDay(1), month.atEndOfMonth()).stream()
                    .reduce(BigDecimal.ZERO, BigDecimal::add);
            BigDecimal adb = sum.divide(BigDecimal.valueOf(month.lengthOfMonth()), 2, RoundingMode.HALF_UP);
            if (adb.compareTo(PRIVILEGE_MIN_ADB) < 0) {
                continue;
            }
            long age = Math.max(0, ChronoUnit.DAYS.between(account.get(0).timestamp().toLocalDate(), asOf));
            rows.add(new Row(latest(account).accountName(), age, latest(account).balance(), adb, tierFor(adb)));
        }
        rows.sort(Comparator.comparing(Row::averageDailyBalance).reversed().thenComparing(Row::name));

        List<String[]> cells = new ArrayList<>();
        for (Row r : rows) {
            cells.add(new String[] {r.name(), String.valueOf(r.age()), money(r.balance()),
                                    money(r.averageDailyBalance()), r.tier()});
        }
        return new Table(new String[] {"AccountName", "AccountAge", "CurrentBalance", "AverageDailyBalance", "PrivilegeTier"}, cells);
    }

    private static String tierFor(BigDecimal averageDailyBalance) {
        if (averageDailyBalance.compareTo(PLATINUM_MIN_ADB) >= 0) {
            return "Platinum";
        }
        return averageDailyBalance.compareTo(GOLD_MIN_ADB) >= 0 ? "Gold" : "Silver";
    }

    // ---- Report 2: Interest Expense Projection (REQ-0007) ----

    private static List<InterestRow> projectInterest(Map<String, List<Transaction>> history) {
        List<InterestRow> rows = new ArrayList<>();
        for (List<Transaction> account : history.values()) {
            BigDecimal balance = latest(account).balance();
            if (balance.compareTo(INTEREST_MIN_BALANCE) >= 0) {
                rows.add(new InterestRow(latest(account).accountName(), balance, expectedInterest(balance, INTEREST_DAYS)));
            }
        }
        rows.sort(Comparator.comparing(InterestRow::interest).reversed().thenComparing(InterestRow::name));
        return rows;
    }

    private static Table interestTable(List<InterestRow> rows) {
        List<String[]> cells = new ArrayList<>();
        for (InterestRow r : rows) {
            cells.add(new String[] {r.name(), money(r.balance()), money(r.interest())});
        }
        return new Table(new String[] {"AccountName", "CurrentBalance", "ExpectedInterest"}, cells);
    }

    // ---- Report 3: Suspicious Client Behavior (REQ-0008) ----

    private static final class DailyActivity {
        private final String accountName;
        private final LocalDate date;
        private BigDecimal withdrawals = BigDecimal.ZERO;
        private BigDecimal deposits = BigDecimal.ZERO;
        private int depositCount = 0;

        DailyActivity(String accountName, LocalDate date) {
            this.accountName = accountName;
            this.date = date;
        }
    }

    private static Table buildSuspiciousBehavior(List<Transaction> transactions) {
        record Row(String name, LocalDate date, BigDecimal withdrawals, int depositCount, BigDecimal deposits,
                   BigDecimal turnover, boolean suspicious) { }

        Map<String, DailyActivity> days = new HashMap<>();
        for (Transaction t : transactions) {
            LocalDate date = t.timestamp().toLocalDate();
            DailyActivity day = days.computeIfAbsent(t.accountNumber() + "|" + date,
                    key -> new DailyActivity(t.accountName(), date));
            if (t.type() == TxType.DEPOSIT) {
                day.deposits = day.deposits.add(t.amount());
                day.depositCount++;
            } else {
                day.withdrawals = day.withdrawals.add(t.amount());
            }
        }

        List<Row> rows = new ArrayList<>();
        for (DailyActivity d : days.values()) {
            // TurnoverVelocity (%) = TotalWithdrawal / TotalDeposit x 100. It is undefined (null) when nothing was deposited that day.
            BigDecimal turnover = d.deposits.signum() > 0
                    ? d.withdrawals.multiply(BigDecimal.valueOf(100)).divide(d.deposits, 2, RoundingMode.HALF_UP)
                    : null;
            boolean suspicious = d.withdrawals.compareTo(SUSPICIOUS_WITHDRAWAL) >= 0
                    || (turnover != null && turnover.compareTo(SUSPICIOUS_TURNOVER) >= 0);
            rows.add(new Row(d.accountName, d.date, d.withdrawals, d.depositCount, d.deposits, turnover, suspicious));
        }
        // Ascending by date; within a date "Suspicious" comes before "Normal" (descending RiskFlagLevel).
        rows.sort(Comparator.comparing(Row::date)
                .thenComparing(r -> r.suspicious() ? 0 : 1)
                .thenComparing(Row::name));

        List<String[]> cells = new ArrayList<>();
        for (Row r : rows) {
            cells.add(new String[] {r.name(), r.date().format(OUTPUT_DATE_FORMAT), money(r.withdrawals()),
                                    String.valueOf(r.depositCount()), money(r.deposits()),
                                    r.turnover() == null ? "N/A" : money(r.turnover()),
                                    r.suspicious() ? "Suspicious" : "Normal"});
        }
        return new Table(new String[] {"AccountName", "Date", "TotalWithdrawalAmounts", "NumberOfDeposits",
                                       "TotalDepositAmounts", "TurnoverVelocity(%)", "RiskFlagLevel"}, cells);
    }

    // ---- Report 4: Monthly Cash Flow & Retention Watch (REQ-0009, custom report) ----

    private static Table buildCashFlow(Map<String, List<Transaction>> history, YearMonth month) {
        record Row(String name, int count, BigDecimal deposits, BigDecimal withdrawals, BigDecimal opening,
                   BigDecimal closing, BigDecimal changePercent, String status) { }

        LocalDate first = month.atDay(1);
        LocalDate last = month.atEndOfMonth();

        List<Row> rows = new ArrayList<>();
        for (List<Transaction> account : history.values()) {
            if (account.get(0).timestamp().toLocalDate().isAfter(last)) {
                continue;   // the account did not exist yet during the reporting month
            }
            int count = 0;
            BigDecimal deposits = BigDecimal.ZERO;
            BigDecimal withdrawals = BigDecimal.ZERO;
            for (Transaction t : account) {
                LocalDate date = t.timestamp().toLocalDate();
                if (date.isBefore(first) || date.isAfter(last)) {
                    continue;
                }
                count++;
                if (t.type() == TxType.DEPOSIT) {
                    deposits = deposits.add(t.amount());
                } else {
                    withdrawals = withdrawals.add(t.amount());
                }
            }
            BigDecimal opening = balanceOnOrBefore(account, first.minusDays(1));
            BigDecimal closing = balanceOnOrBefore(account, last);
            BigDecimal change = opening.signum() > 0
                    ? closing.subtract(opening).multiply(BigDecimal.valueOf(100)).divide(opening, 2, RoundingMode.HALF_UP)
                    : null;

            String status;
            if (change == null) {
                status = "New Account";
            } else if (change.compareTo(RETENTION_RISK_CHANGE) <= 0) {
                status = "Retention Risk";
            } else if (change.compareTo(GROWING_CHANGE) >= 0) {
                status = "Growing";
            } else {
                status = "Stable";
            }
            rows.add(new Row(latest(account).accountName(), count, deposits, withdrawals, opening, closing, change, status));
        }
        // Biggest balance drop first so the bank sees the accounts that need attention at the top.
        rows.sort(Comparator.comparing(Row::changePercent, Comparator.nullsLast(Comparator.<BigDecimal>naturalOrder()))
                .thenComparing(Row::name));

        List<String[]> cells = new ArrayList<>();
        for (Row r : rows) {
            cells.add(new String[] {r.name(), String.valueOf(r.count()), money(r.deposits()), money(r.withdrawals()),
                                    money(r.deposits().subtract(r.withdrawals())), money(r.opening()), money(r.closing()),
                                    r.changePercent() == null ? "N/A" : money(r.changePercent()), r.status()});
        }
        return new Table(new String[] {"AccountName", "NumberOfTransactions", "TotalDeposits", "TotalWithdrawals",
                                       "NetCashFlow", "OpeningBalance", "ClosingBalance", "BalanceChange(%)",
                                       "RetentionStatus"}, cells);
    }

    // ---- summary.json (REQ-0010) ----

    private static void writeSummary(Map<String, List<Transaction>> history, List<Transaction> transactions,
                                     List<InterestRow> interestRows) throws IOException {
        BigDecimal totalDeposits = BigDecimal.ZERO;
        BigDecimal totalWithdrawals = BigDecimal.ZERO;
        for (Transaction t : transactions) {
            if (t.type() == TxType.DEPOSIT) {
                totalDeposits = totalDeposits.add(t.amount());
            } else {
                totalWithdrawals = totalWithdrawals.add(t.amount());
            }
        }
        BigDecimal totalBalance = history.values().stream()
                .map(account -> latest(account).balance())
                .reduce(BigDecimal.ZERO, BigDecimal::add);
        BigDecimal totalInterest = interestRows.stream()
                .map(InterestRow::interest)
                .reduce(BigDecimal.ZERO, BigDecimal::add);

        String json = "{\n"
                + "  \"total_accounts\": " + history.size() + ",\n"
                + "  \"total_deposits\": " + totalDeposits.setScale(2, RoundingMode.HALF_UP).toPlainString() + ",\n"
                + "  \"total_withdrawals\": " + totalWithdrawals.setScale(2, RoundingMode.HALF_UP).toPlainString() + ",\n"
                + "  \"total_balance\": " + totalBalance.setScale(2, RoundingMode.HALF_UP).toPlainString() + ",\n"
                + "  \"total_interest_expense\": " + totalInterest.setScale(2, RoundingMode.HALF_UP).toPlainString() + "\n"
                + "}\n";
        Files.writeString(Path.of(SUMMARY_FILE), json, StandardCharsets.UTF_8);

        System.out.println("Summary State (" + SUMMARY_FILE + "):");
        System.out.print(json);
    }

    // ---- shared report output ----

    /** REQ-0012: comma-formatted, 2-decimal numbers. */
    private static String money(BigDecimal value) {
        return String.format(Locale.US, "%,.2f", value.setScale(2, RoundingMode.HALF_UP));
    }

    private static void emitReport(String title, String fileName, Table table) throws IOException {
        System.out.println(title);
        writeCsv(Path.of(fileName), table);
        printPreview(table, PREVIEW_ROWS);
        System.out.println("(Full table exported to " + fileName + ")\n");
    }

    private static void writeCsv(Path file, Table table) throws IOException {
        StringBuilder csv = new StringBuilder();
        csv.append(String.join(",", table.headers())).append(CSV_EOL);
        for (String[] row : table.rows()) {
            for (int c = 0; c < row.length; c++) {
                csv.append(c == 0 ? "" : ",").append(csvField(row[c]));   // quotes cells like "1,234.50"
            }
            csv.append(CSV_EOL);
        }
        Files.writeString(file, csv, StandardCharsets.UTF_8);
    }

    private static void printPreview(Table table, int limit) {
        List<String[]> shown = table.rows().subList(0, Math.min(limit, table.rows().size()));
        if (shown.isEmpty()) {
            System.out.println("(no rows matched this report's filter)");
            return;
        }
        int columns = table.headers().length;
        int[] width = new int[columns];
        boolean[] numeric = new boolean[columns];
        for (int c = 0; c < columns; c++) {
            width[c] = table.headers()[c].length();
            numeric[c] = true;
            for (String[] row : shown) {
                width[c] = Math.max(width[c], row[c].length());
                numeric[c] &= row[c].matches("-?[\\d,]+(\\.\\d+)?");
            }
        }
        printTableRow(table.headers(), width, new boolean[columns]);
        StringBuilder rule = new StringBuilder();
        for (int c = 0; c < columns; c++) {
            rule.append(c == 0 ? "" : "-+-").append("-".repeat(width[c]));
        }
        System.out.println(rule);
        for (String[] row : shown) {
            printTableRow(row, width, numeric);
        }
    }

    private static void printTableRow(String[] cells, int[] width, boolean[] rightAligned) {
        StringBuilder line = new StringBuilder();
        for (int c = 0; c < cells.length; c++) {
            line.append(c == 0 ? "" : " | ")
                .append(String.format("%" + (rightAligned[c] ? "" : "-") + width[c] + "s", cells[c]));
        }
        System.out.println(line.toString().stripTrailing());
    }

    // =====================================================================
    // CONSOLE INPUT / OUTPUT HELPERS
    // =====================================================================

    private static void printFeedback(String message) {
        System.out.println("\n***");
        System.out.println(message);
        printSeparator();
    }

    private static void printSeparator() {
        System.out.println("\n=========================================\n");
    }

    private static String readLine() {
        return scanner.nextLine();
    }

    private static boolean readYesNo(String prompt) {
        while (true) {
            System.out.print(prompt);
            String input = readLine().trim();
            if (input.equalsIgnoreCase("Y")) {
                return true;
            }
            if (input.equalsIgnoreCase("N")) {
                return false;
            }
            System.out.println("Invalid input. Please enter Y or N.");
        }
    }

    private static String readNewAccountName() {
        System.out.println("Format: " + NAME_TEMPLATE + " (e.g., " + NAME_EXAMPLE + ")");
        while (true) {
            System.out.print("Account Name: ");
            String input = normalizeName(readLine());

            if (input.isEmpty()) {
                System.out.println("Input cannot be empty. Please try again.");
            } else if (!input.matches(NAME_PATTERN)) {
                System.out.println("Invalid format. Account name must follow: " + NAME_TEMPLATE
                        + " (e.g., " + NAME_EXAMPLE + ").");
                System.out.println("Use at least two words made of letters, periods, hyphens or apostrophes only (no commas).");
            } else if (findAccountByName(input) != null) {
                System.out.println("An account with this name already exists. Please enter a different name.");
            } else {
                return input;
            }
        }
    }

    private static int readInt(String prompt, int min, int max) {
        while (true) {
            System.out.print(prompt);
            String input = readLine().trim();
            try {
                int value = Integer.parseInt(input);
                if (value >= min && value <= max) {
                    return value;
                }
                System.out.printf("Out of bounds. Please select a number between %d and %d.\n", min, max);
            } catch (NumberFormatException e) {
                System.out.println("Invalid input. Please enter a valid integer.");
            }
        }
    }

    private static BigDecimal readAmount(String prompt, BigDecimal min, BigDecimal max, String overMaxMessage) {
        while (true) {
            System.out.print(prompt);
            String input = readLine().trim();

            if (!input.matches("\\d+(\\.\\d{1,2})?")) {
                if (input.matches("\\d+\\.\\d+")) {
                    System.out.println("Too many decimal places. Use at most 2.");
                } else {
                    System.out.println("Invalid input. Please enter a valid positive number (e.g., 100 or 100.50).");
                }
                continue;
            }

            BigDecimal value = new BigDecimal(input).setScale(2, RoundingMode.UNNECESSARY);
            if (value.compareTo(min) < 0) {
                System.out.printf("Amount must be at least %.2f.\n", min);
            } else if (value.compareTo(max) > 0) {
                System.out.println(overMaxMessage);
            } else {
                return value;
            }
        }
    }
}