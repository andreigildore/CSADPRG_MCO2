/********************
Last names: Cayanan, Gildore, Go, Rodriguez
Language: C
Paradigm(s): Procedural, Imperative
********************/

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <time.h>

#define MAX_ACCOUNTS 500
#define MAX_TXNS 20000
#define CSV_FILE "bank_transactions.csv"

typedef struct {
    char name[100], date[16], time_str[16], currency[10], type[16];
    long long acct_num;
    double amount, balance;
    int day, month, year;
    long serial;
} Transaction;

typedef struct {
    char name[100];
    long long acct_num;
    double balance;
    long open_serial, last_serial;
} AccountInfo;

typedef struct { char name[100], tier[16]; int age; double bal, adb; } R1Row;
typedef struct { char name[100]; double bal, interest; } R2Row;
typedef struct { char name[100], date[16], risk[16]; long serial; double w_amt, d_amt, vel; int d_cnt; } R3Row;
typedef struct { char name[100]; int count; double dep, with, net; } R4Row;

Transaction txns[MAX_TXNS];
AccountInfo accounts[MAX_ACCOUNTS];
int txn_count = 0, raw_rows = 0, err_rows = 0, account_count = 0, is_loaded = 0;

// --- Date & Formatting Helpers ---

int is_leap(int y) { return (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0); }

int month_days(int m, int y) {
    int d[] = {0, 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31};
    return (m == 2 && is_leap(y)) ? 29 : (m >= 1 && m <= 12 ? d[m] : 30);
}

long to_serial(int d, int m, int y) {
    long total = d;
    for (int yr = 1970; yr < y; yr++) total += is_leap(yr) ? 366 : 365;
    for (int mo = 1; mo < m; mo++) total += month_days(mo, y);
    return total;
}

void format_comma(double val, char *out) {
    char raw[64];
    int neg = val < 0, idx = 0;
    if (neg) val = -val;
    sprintf(raw, "%.2f", val);
    int int_len = (int)(strchr(raw, '.') - raw);
    if (neg) out[idx++] = '-';
    for (int i = 0; i < int_len; i++) {
        if (i > 0 && (int_len - i) % 3 == 0) out[idx++] = ',';
        out[idx++] = raw[i];
    }
    strcpy(out + idx, raw + int_len);
}

void now_datetime(char *d_buf, char *t_buf) {
    time_t now = time(NULL);
    struct tm *t = localtime(&now);
    sprintf(d_buf, "%02d/%02d/%04d", t->tm_mday, t->tm_mon + 1, t->tm_year + 1900);
    sprintf(t_buf, "%02d:%02d:%02d", t->tm_hour, t->tm_min, t->tm_sec);
}

int find_account(const char *name) {
    for (int i = 0; i < account_count; i++)
        if (strcasecmp(accounts[i].name, name) == 0) return i;
    return -1;
}

// --- Data Ingestion & Persistence ---

int load_csv(int verbose) {
    FILE *fp = fopen(CSV_FILE, "r");
    if (!fp) {
        if (verbose) printf("Error: Cannot open %s\n", CSV_FILE);
        return 0;
    }

    char line[512];
    txn_count = raw_rows = err_rows = account_count = 0;
    if (!fgets(line, sizeof(line), fp)) { fclose(fp); return 0; }

    while (fgets(line, sizeof(line), fp)) {
        line[strcspn(line, "\r\n")] = '\0';
        if (strlen(line) == 0) continue;
        raw_rows++;

        char *cols[8], *p = line;
        int c = 0;
        cols[c++] = p;
        while (*p && c < 8) {
            if (*p == ',') { *p = '\0'; cols[c++] = p + 1; }
            p++;
        }

        int d, m, y;
        char *e1, *e2, *e3;
        if (c < 8 || !strlen(cols[0]) || sscanf(cols[2], "%d/%d/%d", &d, &m, &y) != 3 ||
            m < 1 || m > 12 || d < 1 || d > month_days(m, y)) {
            err_rows++; continue;
        }

        long long acct = strtoll(cols[1], &e1, 10);
        double amt = strtod(cols[5], &e2), bal = strtod(cols[7], &e3);
        if (*e1 || *e2 || *e3) { err_rows++; continue; }
        if (strcmp(cols[4], "PHP") != 0) continue;

        Transaction *t = &txns[txn_count++];
        strcpy(t->name, cols[0]); t->acct_num = acct;
        strcpy(t->date, cols[2]); strcpy(t->time_str, cols[3]);
        strcpy(t->currency, cols[4]); t->amount = amt; t->balance = bal;
        strcpy(t->type, cols[6]);
        for (int i = 0; t->type[i]; i++) t->type[i] = tolower((unsigned char)t->type[i]);
        t->day = d; t->month = m; t->year = y; t->serial = to_serial(d, m, y);

        int idx = -1;
        for (int i = 0; i < account_count; i++)
            if (accounts[i].acct_num == acct) { idx = i; break; }

        if (idx == -1 && account_count < MAX_ACCOUNTS) {
            idx = account_count++;
            strcpy(accounts[idx].name, t->name);
            accounts[idx].acct_num = acct;
            accounts[idx].open_serial = accounts[idx].last_serial = t->serial;
            accounts[idx].balance = bal;
        } else if (idx != -1) {
            if (t->serial < accounts[idx].open_serial) accounts[idx].open_serial = t->serial;
            if (t->serial >= accounts[idx].last_serial) {
                accounts[idx].last_serial = t->serial;
                accounts[idx].balance = bal;
            }
        }
    }
    fclose(fp);
    is_loaded = 1;
    if (verbose)
        printf("Processing dataset... (%d rows loaded, %d filtered for PHP currency, %d errors skipped)\n\n",
               raw_rows, txn_count, err_rows);
    return 1;
}

void append_csv(const char *name, long long acct, double amt, const char *type, double bal) {
    char d_buf[16], t_buf[16];
    now_datetime(d_buf, t_buf);
    FILE *fp = fopen(CSV_FILE, "a");
    if (fp) {
        fprintf(fp, "\n%s,%lld,%s,%s,PHP,%.2f,%s,%.2f", name, acct, d_buf, t_buf, amt, type, bal);
        fclose(fp);
    }
    load_csv(0);
}

void handle_cash_txn(int is_deposit) {
    char repeat, name[100];
    double amt;
    do {
        printf("%s Amount\nAccount Name: ", is_deposit ? "Deposit" : "Withdraw");
        scanf(" %99[^\n]", name);
        int idx = find_account(name);
        if (idx == -1) {
            printf("Error: Account not found.\n\n");
        } else {
            printf("Current Balance: %.2f\nCurrency: PHP\n%s Amount: ",
                   accounts[idx].balance, is_deposit ? "Deposit" : "Withdraw");
            scanf("%lf", &amt);
            if (amt <= 0 || (!is_deposit && amt > accounts[idx].balance)) {
                printf("Error: Invalid amount or insufficient balance.\n\n");
            } else {
                double new_bal = is_deposit ? accounts[idx].balance + amt : accounts[idx].balance - amt;
                append_csv(accounts[idx].name, accounts[idx].acct_num, amt,
                           is_deposit ? "deposit" : "withdrawal", new_bal);
                printf("Updated Balance: %.2f\n\n", new_bal);
            }
        }
        printf("%s another amount? (Y/N): ", is_deposit ? "Deposit" : "Withdraw");
        scanf(" %c", &repeat); printf("\n");
    } while (repeat == 'Y' || repeat == 'y');
}

// --- Report Generation Module ---

void generate_reports() {
    if (!is_loaded && !load_csv(1)) return;
    printf("Generating reports...\n");
    printf("Outputs saved to individual files...\n\n");

    long max_ser = 0;
    int curr_m = 1, curr_y = 2026;
    for (int i = 0; i < txn_count; i++) {
        if (txns[i].serial > max_ser) {
            max_ser = txns[i].serial; curr_m = txns[i].month; curr_y = txns[i].year;
        }
    }

    // Use previous completed month (October 2026) for Report 1's "last month"
    int last_m = (curr_m == 1) ? 12 : curr_m - 1;
    int last_y = (curr_m == 1) ? curr_y - 1 : curr_y;
    int days_mo = month_days(last_m, last_y);
    long start_ser = to_serial(1, last_m, last_y), end_ser = to_serial(days_mo, last_m, last_y);

    // 1. Banking Privilege Tiers
    static R1Row r1[MAX_ACCOUNTS];
    int r1_n = 0;
    for (int a = 0; a < account_count; a++) {
        double run_bal = 0, sum_eod = 0;
        for (int i = 0; i < txn_count; i++)
            if (txns[i].acct_num == accounts[a].acct_num && txns[i].serial < start_ser)
                run_bal = txns[i].balance;

        for (long s = start_ser; s <= end_ser; s++) {
            for (int i = 0; i < txn_count; i++)
                if (txns[i].acct_num == accounts[a].acct_num && txns[i].serial == s)
                    run_bal = txns[i].balance;
            if (s >= accounts[a].open_serial) sum_eod += run_bal;
        }
        double adb = sum_eod / days_mo;
        if (adb >= 100000.0) {
            strcpy(r1[r1_n].name, accounts[a].name);
            r1[r1_n].age = (int)(max_ser - accounts[a].open_serial);
            r1[r1_n].bal = accounts[a].balance; r1[r1_n].adb = adb;
            strcpy(r1[r1_n].tier, adb >= 1000000.0 ? "Platinum" : (adb >= 500000.0 ? "Gold" : "Silver"));
            r1_n++;
        }
    }
    for (int i = 0; i < r1_n - 1; i++)
        for (int j = i + 1; j < r1_n; j++)
            if (r1[j].adb > r1[i].adb) { R1Row tmp = r1[i]; r1[i] = r1[j]; r1[j] = tmp; }

    FILE *f1 = fopen("report1_banking_privilege_tiers.csv", "w");
    fprintf(f1, "AccountName,AccountAge,CurrentBalance,AverageDailyBalance,PrivilegeTier\n");
    printf("Report 1: Banking Privilege Tiers\n");
    printf("  %-20s  %-10s  %-15s  %-19s  %-13s\n", "AccountName", "AccountAge", "CurrentBalance", "AverageDailyBalance", "PrivilegeTier");
    for (int i = 0; i < r1_n; i++) {
        char b1[32], b2[32]; format_comma(r1[i].bal, b1); format_comma(r1[i].adb, b2);
        fprintf(f1, "%s,%d,\"%s\",\"%s\",%s\n", r1[i].name, r1[i].age, b1, b2, r1[i].tier);
        if (i < 2) printf("  %-20s  %10d  %15s  %19s  %-13s\n", r1[i].name, r1[i].age, b1, b2, r1[i].tier);
    }
    fclose(f1);
    printf("(Full table exported to report1_banking_privilege_tiers.csv)\n\n");

    // 2. Interest Expense Projection
    static R2Row r2[MAX_ACCOUNTS];
    int r2_n = 0;
    double tot_int_exp = 0;
    for (int a = 0; a < account_count; a++) {
        if (accounts[a].balance >= 10000.0) {
            double sim = accounts[a].balance, exp_int = 0;
            for (int d = 0; d < 30; d++) { double di = sim * (0.05 / 365.0); exp_int += di; sim += di; }
            strcpy(r2[r2_n].name, accounts[a].name);
            r2[r2_n].bal = accounts[a].balance; r2[r2_n].interest = exp_int;
            tot_int_exp += exp_int; r2_n++;
        }
    }
    for (int i = 0; i < r2_n - 1; i++)
        for (int j = i + 1; j < r2_n; j++)
            if (r2[j].interest > r2[i].interest) { R2Row tmp = r2[i]; r2[i] = r2[j]; r2[j] = tmp; }

    FILE *f2 = fopen("report2_interest_expense_projection.csv", "w");
    fprintf(f2, "AccountName,CurrentBalance,ExpectedInterest\n");
    printf("Report 2: Interest Expense Projection\n");
    printf("  %-20s  %-15s  %-16s\n", "AccountName", "CurrentBalance", "ExpectedInterest");
    for (int i = 0; i < r2_n; i++) {
        char b1[32], b2[32]; format_comma(r2[i].bal, b1); format_comma(r2[i].interest, b2);
        fprintf(f2, "%s,\"%s\",\"%s\"\n", r2[i].name, b1, b2);
        if (i < 2) printf("  %-20s  %15s  %16s\n", r2[i].name, b1, b2);
    }
    fclose(f2);
    printf("(Full table exported to report2_interest_expense_projection.csv)\n\n");

    // 3. Suspicious Client Behavior
    static R3Row r3[MAX_TXNS];
    int r3_n = 0;
    for (int i = 0; i < txn_count; i++) {
        int idx = -1;
        for (int j = 0; j < r3_n; j++)
            if (r3[j].serial == txns[i].serial && strcmp(r3[j].name, txns[i].name) == 0) { idx = j; break; }
        if (idx == -1) {
            idx = r3_n++;
            strcpy(r3[idx].name, txns[i].name); strcpy(r3[idx].date, txns[i].date);
            r3[idx].serial = txns[i].serial; r3[idx].w_amt = r3[idx].d_amt = 0; r3[idx].d_cnt = 0;
        }
        if (strcmp(txns[i].type, "withdrawal") == 0) r3[idx].w_amt += txns[i].amount;
        else { r3[idx].d_cnt++; r3[idx].d_amt += txns[i].amount; }
    }
    for (int i = 0; i < r3_n; i++) {
        r3[i].vel = r3[i].d_amt > 0 ? (r3[i].w_amt / r3[i].d_amt) * 100.0 : (r3[i].w_amt > 0 ? 100.0 : 0.0);
        strcpy(r3[i].risk, (r3[i].w_amt >= 500000.0 || r3[i].vel >= 90.0) ? "Suspicious" : "Normal");
    }
    for (int i = 0; i < r3_n - 1; i++) {
        for (int j = i + 1; j < r3_n; j++) {
            int risk_cmp = strcmp(r3[j].risk, r3[i].risk);
            int swap = (r3[j].serial < r3[i].serial) ||
                       (r3[j].serial == r3[i].serial && risk_cmp > 0) ||
                       (r3[j].serial == r3[i].serial && risk_cmp == 0 && strcmp(r3[j].name, r3[i].name) < 0);
            if (swap) { R3Row tmp = r3[i]; r3[i] = r3[j]; r3[j] = tmp; }
        }
    }

    FILE *f3 = fopen("report3_suspicious_client_behavior.csv", "w");
    fprintf(f3, "AccountName,Date,TotalWithdrawalAmounts,NumberOfDeposits,TotalDepositAmounts,TurnoverVelocity,RiskFlagLevel\n");
    printf("Report 3: Suspicious Client Behavior\n");
    printf("  %-18s  %-10s  %-22s  %-16s  %-19s  %-16s  %-13s\n",
           "AccountName", "Date", "TotalWithdrawalAmounts", "NumberOfDeposits", "TotalDepositAmounts", "TurnoverVelocity", "RiskFlagLevel");
    for (int i = 0; i < r3_n; i++) {
        char b1[32], b2[32], b3[32];
        format_comma(r3[i].w_amt, b1); format_comma(r3[i].d_amt, b2); format_comma(r3[i].vel, b3);
        fprintf(f3, "%s,%s,\"%s\",%d,\"%s\",\"%s\",%s\n", r3[i].name, r3[i].date, b1, r3[i].d_cnt, b2, b3, r3[i].risk);
        if (i < 2) printf("  %-18s  %-10s  %22s  %16d  %19s  %16s  %-13s\n",
                          r3[i].name, r3[i].date, b1, r3[i].d_cnt, b2, b3, r3[i].risk);
    }
    fclose(f3);
    printf("(Full table exported to report3_suspicious_client_behavior.csv)\n\n");

    // 4. Custom Report: Monthly Cashflow Summary
    static R4Row r4[MAX_ACCOUNTS];
    for (int a = 0; a < account_count; a++) {
        strcpy(r4[a].name, accounts[a].name);
        r4[a].count = 0; r4[a].dep = r4[a].with = 0;
        for (int i = 0; i < txn_count; i++) {
            if (txns[i].acct_num == accounts[a].acct_num && txns[i].month == curr_m && txns[i].year == curr_y) {
                r4[a].count++;
                if (strcmp(txns[i].type, "deposit") == 0) r4[a].dep += txns[i].amount;
                else r4[a].with += txns[i].amount;
            }
        }
        r4[a].net = r4[a].dep - r4[a].with;
    }
    for (int i = 0; i < account_count - 1; i++)
        for (int j = i + 1; j < account_count; j++)
            if (r4[j].net > r4[i].net) { R4Row tmp = r4[i]; r4[i] = r4[j]; r4[j] = tmp; }

    FILE *f4 = fopen("report4_monthly_cashflow_summary.csv", "w");
    fprintf(f4, "AccountName,TransactionCount,TotalDeposits,TotalWithdrawals,NetCashflow\n");
    printf("Report 4: Monthly Cashflow Summary\n");
    printf("  %-20s  %-16s  %-15s  %-16s  %-15s\n",
           "AccountName", "TransactionCount", "TotalDeposits", "TotalWithdrawals", "NetCashflow");
    for (int i = 0; i < account_count; i++) {
        char b1[32], b2[32], b3[32];
        format_comma(r4[i].dep, b1); format_comma(r4[i].with, b2); format_comma(r4[i].net, b3);
        fprintf(f4, "%s,%d,\"%s\",\"%s\",\"%s\"\n", r4[i].name, r4[i].count, b1, b2, b3);
        if (i < 2) printf("  %-20s  %16d  %15s  %16s  %15s\n", r4[i].name, r4[i].count, b1, b2, b3);
    }
    fclose(f4);
    printf("(Full table exported to report4_monthly_cashflow_summary.csv)\n\n");

    // Summary JSON
    double tot_dep = 0, tot_with = 0, tot_bal = 0;
    for (int i = 0; i < txn_count; i++) {
        if (strcmp(txns[i].type, "deposit") == 0) tot_dep += txns[i].amount;
        else tot_with += txns[i].amount;
    }
    for (int a = 0; a < account_count; a++) tot_bal += accounts[a].balance;

    FILE *fj = fopen("summary.json", "w");
    fprintf(fj, "{\n  \"total_accounts\": %d,\n  \"total_deposits\": %.2f,\n  \"total_withdrawals\": %.2f,\n  \"total_balance\": %.2f,\n  \"total_interest_expense\": %.2f\n}\n",
            account_count, tot_dep, tot_with, tot_bal, tot_int_exp);
    fclose(fj);

    printf("Summary State (summary.json):\n{\"total_accounts\": %d, \"total_deposits\": %.2f, \"total_withdrawals\": %.2f, \"total_balance\": %.2f, \"total_interest_expense\": %.2f}\n\n",
           account_count, tot_dep, tot_with, tot_bal, tot_int_exp);
}

// --- Main Menu ---

int main() {
    int choice;
    char nav = 'Y';
    double rates[7] = {0.0, 1.0, 52.00, 0.40, 84.00, 72.00, 9.00};

    load_csv(0);

    do {
        printf("Select Transaction:\n[1] Register Account\n[2] Deposit Amount\n[3] Withdraw Amount\n"
               "[4] Currency Exchange\n[5] Record Exchange Rates\n[6] Show Interest Amount\n[7] Generate Reports\n\nChoice: ");
        if (scanf("%d", &choice) != 1) return 0;
        printf("\n");

        switch (choice) {
            case 1: {
                char repeat, name[100];
                double init_dep;
                do {
                    printf("Register Account\nAccount Name: ");
                    scanf(" %99[^\n]", name);
                    if (find_account(name) != -1) {
                        printf("Error: Account already exists.\n\n");
                    } else {
                        printf("Initial Deposit: ");
                        scanf("%lf", &init_dep);
                        if (init_dep < 5000.0) {
                            printf("Error: Minimum initial deposit is Php. 5,000.00.\n\n");
                        } else {
                            long long max_id = 1092000000LL;
                            for (int i = 0; i < account_count; i++)
                                if (accounts[i].acct_num > max_id) max_id = accounts[i].acct_num;
                            append_csv(name, max_id + 1, init_dep, "deposit", init_dep);
                            printf("Account created successfully!\n\n");
                        }
                    }
                    printf("Register another account? (Y/N): ");
                    scanf(" %c", &repeat); printf("\n");
                } while (repeat == 'Y' || repeat == 'y');
                nav = 'Y';
                break;
            }
            case 2: handle_cash_txn(1); nav = 'Y'; break;
            case 3: handle_cash_txn(0); nav = 'Y'; break;
            case 4: {
                char repeat;
                int src, tgt;
                double amt;
                do {
                    printf("Foreign Currency Exchange\n[1] PHP [2] USD [3] JPY [4] GBP [5] EUR [6] CNY\nSource Currency: ");
                    scanf("%d", &src);
                    printf("Source Amount: ");
                    scanf("%lf", &amt);
                    printf("Exchange Currency: ");
                    scanf("%d", &tgt);
                    if (src >= 1 && src <= 6 && tgt >= 1 && tgt <= 6)
                        printf("Exchange Amount: %.2f\n\n", (amt * rates[src]) / rates[tgt]);
                    else
                        printf("Invalid currency selection.\n\n");
                    printf("Convert another currency (Y/N)? ");
                    scanf(" %c", &repeat); printf("\n");
                } while (repeat == 'Y' || repeat == 'y');
                nav = 'Y';
                break;
            }
            case 5: {
                int sel;
                double val;
                printf("Record Exchange Rate\n[1] PHP [2] USD [3] JPY [4] GBP [5] EUR [6] CNY\nSelect Foreign Currency: ");
                scanf("%d", &sel);
                printf("Exchange Rate: ");
                scanf("%lf", &val);
                if (sel >= 2 && sel <= 6) rates[sel] = val;
                printf("\nBack to the Main Menu (Y/N): ");
                scanf(" %c", &nav); printf("\n");
                break;
            }
            case 6: {
                char name[100];
                int days;
                printf("Show Interest Amount\nAccount Name: ");
                scanf(" %99[^\n]", name);
                int idx = find_account(name);
                double bal = (idx != -1) ? accounts[idx].balance : 1000.0;
                printf("Current Balance: %.2f\nCurrency: PHP\nInterest Rate: 5%%\nTotal Number of Days: ", bal);
                scanf("%d", &days);
                printf("Day\tInterest\tBalance\n");
                for (int d = 1; d <= days; d++) {
                    double di = (int)((bal * (0.05 / 365.0)) * 100.0 + 0.5) / 100.0;
                    bal += di;
                    printf("%d\t%.2f\t\t%.2f\n", d, di, bal);
                }
                printf("\nBack to the Main Menu (Y/N): ");
                scanf(" %c", &nav); printf("\n");
                break;
            }
            case 7: {
                int rc;
                do {
                    printf("Generate Reports\n[1] Load the file\n[2] Generate Reports\n[0] Back to Main Menu\nEnter choice: ");
                    if (scanf("%d", &rc) != 1) return 0;
                    printf("\n");
                    if (rc == 1) load_csv(1);
                    else if (rc == 2) generate_reports();
                } while (rc != 0);
                nav = 'Y';
                break;
            }
            default: nav = 'Y'; break;
        }
    } while (nav == 'Y' || nav == 'y');

    return 0;
}