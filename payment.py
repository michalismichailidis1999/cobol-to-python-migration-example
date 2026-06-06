from decimal import Decimal, ROUND_HALF_UP
import sys
import sqlite3
from typing import Any, Dict, List
from datetime import datetime

if len(sys.argv) != 3:
    raise Exception("Missing script arguments. Script requires the following 2 arguments:\n<unprocessed_transaction_input_file_path>\n<processed_transaction_output_file_path>")

#region db connection

# this will probably also be converted to a db if performance is not critical
# in such case sqlite is the best choice, but account updates will need to be transfered also
# in sqlite instance
conn = sqlite3.connect('example.db')

cursor = conn.cursor()

#endregion

#region Models

class PaymentTransaction:
    def __init__(self):
        self.transaction_id: str = "" # 12 chars
        self.account_from: str = "" # 10 chars
        self.account_to: str = "" # 10 chars
        self.amount: Decimal = Decimal(0)
        self.currency: str = ""
        self.type: str = ""
        self.date: str = ""
        self.swift_code: str = ""
        self.reference_number: str = ""
        self.priority: int = 0

        self.fx_rated_amount: Decimal = Decimal(0)

    @staticmethod
    def parse_from_file_record(file_record: str) -> PaymentTransaction:
        print(file_record)
        tx = PaymentTransaction()

        tx.transaction_id = file_record[0:12].strip()
        tx.account_from = file_record[12:22].strip()
        tx.account_to = file_record[22:32].strip()
        amount: str = file_record[32:45].strip()
        tx.amount = Decimal(amount[:-2] + "." + amount[-2:])
        tx.currency = file_record[45:48].strip()
        tx.type = file_record[48:50].strip()
        tx.date = file_record[50:58].strip()
        tx.swift_code = file_record[58:69].strip()
        tx.reference_number = file_record[69:85].strip()
        tx.priority = int(file_record[85:86].strip())

        return tx
    
    def __str__(self):
        return f"{self.transaction_id},{self.account_from},{self.account_to},{self.amount},{self.currency},PROC,{self.date},{self.fx_rated_amount}\n"
    
class Account:
    def __init__(self, account_id: str, balance: Decimal, status: str, type: str, currency: str, limit: Decimal, country: str):
        self.account_id: str = account_id
        self.balance: Decimal = balance
        self.status: str = status
        self.type: str = type
        self.currency: str = currency
        self.limit: Decimal = limit
        self.country: str = country
    
    @staticmethod
    def from_row(row: Any) -> Account:
        acc = Account(
            account_id=row[0],
            balance=Decimal(row[1]),
            status=row[2],
            type=row[3],
            currency=row[4],
            limit=Decimal(row[5]),
            country=row[6]
        )
        return acc
    
class ProcessError:
    def __init__(self, tx_id: str, account_from: str, err_code: str, err_msg: str):
        self.tx_id: str = tx_id # 12 chars
        self.account_from: str = account_from # 10 chars
        self.err_code: str = err_code # 4 chars
        self.err_msg: str = err_msg[:80] # 80 chars

    def __str__(self):
        chunks = [
            self.tx_id.ljust(12),
            " ",
            self.account_from.ljust(10),
            " ",
            self.err_code.ljust(4),
            " ",
            self.err_msg.ljust(80),
            "".ljust(91)
        ]

        return "".join(chunks)
    
class PaymentProcessException(Exception):
    def __init__(self, err_code: str, err_msg: str):
        self.err_code: str = err_code
        self.err_msg: str = err_msg

#endregion

#region constants
TX_HIGH_AMOUNT_THRES = Decimal('50000000.00')
TX_MID_AMOUNT_THRES = Decimal('10000000.00')
TX_LOW_AMOUNT_THRES = Decimal('100.00')

EC_COUNTRY_HIGH_AMOUNT_THRES = TX_HIGH_AMOUNT_THRES * Decimal('1.2')

VALID_TX_TYPES = set([
    'CR', 'DT', 'TF', 'IN', 'RP'
])

EC_COUNTRIES = set([
    'DE', 'FR', 'NL', 'BE', 'IT', 'ES',
    'PT', 'GR', 'AT', 'FI', 'SE', 'DK'
])

ADD_AMOUNT_TX_TYPES = set(['CR', 'IN', 'RP'])
#endregion

#region global variables
total_errors: int = 0
errors_list: List[ProcessError] = []

err_output_file = "./errors.txt" # this will autogenerate to match processing file

fx_rates: Dict[str, Decimal] = {}

current_date = datetime.now().strftime("%Y%m%d") # yyyyMMdd

skipped_transactions = 0

total_amount = Decimal('0.0')
#endregion

#region helper methods
def write_batched_errors():
    global errors_list, err_output_file

    with open(err_output_file, 'a') as f:
        f.writelines([str(err) for err in errors_list])

    errors_list.clear()

def create_process_error(tx_id: str, account_from: str, err_code: str, err_msg: str):
    global errors_list, total_errors

    errors_list.append(ProcessError(tx_id=tx_id, account_from=account_from, err_code=err_code, err_msg=err_msg))
    total_errors += 1

    if len(errors_list) >= 1000:
        write_batched_errors()

def load_all_fx_rates():
    # this would make a database call to fetch all those
    global fx_rates
    
    fx_rates["EUR"] = Decimal("1.0")
    fx_rates["USD"] = Decimal("0.9213")
    fx_rates["GBP"] = Decimal("1.1534")
    fx_rates["CHF"] = Decimal("1.042")
    fx_rates["SEK"] = Decimal("0.0865")
    fx_rates["DKK"] = Decimal("0.1342")
    fx_rates["NOK"] = Decimal("0.0881")
    fx_rates["PLN"] = Decimal("0.2215")
#endregion

#region business logic methods

def validate_payment_transaction(tx: PaymentTransaction):
    global TX_LOW_AMOUNT_THRES, VALID_TX_TYPES, fx_rates
    if len(tx.transaction_id) == 0:
        raise PaymentProcessException('E001', 'TRANSACTION ID IS BLANK')
    
    if tx.amount <= TX_LOW_AMOUNT_THRES:
        raise PaymentProcessException('E002', 'AMOUNT BELOW MINIMUM THRESHOLD')
    
    if tx.type not in VALID_TX_TYPES:
        raise PaymentProcessException('E003', 'INVALID TRANSACTION TYPE')
    
    if tx.currency not in fx_rates:
        raise PaymentProcessException('E004', 'UNSUPPORTED CURRENCY CODE')
    
    if tx.date < '19870101':
        raise PaymentProcessException('E005', 'TRANSACTION DATE OUT OF RANGE')
    
def check_account_from(tx: PaymentTransaction) -> Account:
    global cursor

    cursor.execute("SELECT id, balance, status, type, currency, limit, country FROM accounts WHERE id = ?", (tx.account_from,))

    results = cursor.fetchall()

    if len(results) == 0:
        raise PaymentProcessException('E010', 'SOURCE ACCOUNT NOT FOUND')
    
    acc = Account.from_row(results[0])

    # STATUS
    # 02 = FROZEN
    # 03 = CLOSED
    # 01 = ACTIVE
    # TYPE 7 = INTERNAL SETTLEMENT -- ALWAYS ALLOW
    if acc.type == '7':
        return acc
    
    if acc.status == '03':
        raise PaymentProcessException('E011', 'SOURCE ACCOUNT IS CLOSED')
    
    if acc.status == '02':
        raise PaymentProcessException('E012', 'SOURCE ACCOUNT IS FROZEN')
    
    return acc
    
def apply_fx_rate(tx: PaymentTransaction):
    tx.fx_rated_amount = (fx_rates[tx.currency] * tx.amount).quantize(Decimal('1.00'), rounding=ROUND_HALF_UP)

def check_limits(tx: PaymentTransaction, acc: Account):
    global TX_HIGH_AMOUNT_THRES, EC_COUNTRIES, EC_COUNTRY_HIGH_AMOUNT_THRES

    if acc.type == '7' or tx.priority == 9:
        return
    
    if tx.fx_rated_amount > TX_HIGH_AMOUNT_THRES and (acc.country not in EC_COUNTRIES or tx.fx_rated_amount > EC_COUNTRY_HIGH_AMOUNT_THRES):
        raise PaymentProcessException('E020', 'AMOUNT EXCEEDS HIGH VALUE LIMIT')
    
    if (tx.type == 'DT' or tx.type == 'TF') and (acc.balance - tx.amount) < acc.limit and acc.limit < 0:
        raise PaymentProcessException('E021', 'INSUFFICIENT FUNDS')
    
def update_account(tx: PaymentTransaction, acc: Account):
    global ADD_AMOUNT_TX_TYPES

    # CR ADDS TO BALANCE 
    # DT/TF SUBTRACTS 
    # IN/RP ADDS
    if tx.type in ADD_AMOUNT_TX_TYPES:
        acc.balance += tx.amount
    else:
        acc.balance -= tx.amount

    try:
        cursor.execute('UPDATE accounts SET balance = ? WHERE id = ?', (acc.balance,acc.account_id,))

        conn.commit()
    except Exception as e:
        raise Exception(f"Failed to update account's {acc.account_id} balance. Reason: {e}")

#endregion

load_all_fx_rates() # asyncio would be used here if it was db call

with open(sys.argv[1], 'r') as tx_input_f:
    with open(sys.argv[2], 'w') as tx_output_f:
        total_records: int = 0
        record_ptr: PaymentTransaction | None = None

        for tx_record in tx_input_f.readlines():
            try:
                record_ptr = None

                tx = PaymentTransaction.parse_from_file_record(tx_record)
                record_ptr = tx

                if tx.type == 'XB':
                    skipped_transactions += 1
                    continue

                validate_payment_transaction(tx)

                acc = check_account_from(tx)

                apply_fx_rate(tx)

                check_limits(tx, acc)

                update_account(tx, acc)

                total_amount += tx.amount

                # the output format will change to something new
                tx_output_f.write(str(tx))
            except PaymentProcessException as e:
                create_process_error(
                    tx_id=(record_ptr.transaction_id if record_ptr else ""),
                    account_from=(record_ptr.account_from if record_ptr else ""),
                    err_code=e.err_code,
                    err_msg=e.err_msg
                )
            except Exception as e:
                create_process_error(
                    tx_id=(record_ptr.transaction_id if record_ptr else ""),
                    account_from=(record_ptr.account_from if record_ptr else ""),
                    err_code="001",
                    err_msg=f"{e}"
                )
            finally:
                total_records += 1

        total_successful: int = total_records - total_errors

conn.close()

print(f"RECORDS READ {total_records}")
print(f"RECORDS OK {total_successful}")
print(f"RECORDS ERROR {total_errors}")
print(f"RECORDS SKIPPED {skipped_transactions}")
print(f"TOTAL AMOUNT {total_amount}")