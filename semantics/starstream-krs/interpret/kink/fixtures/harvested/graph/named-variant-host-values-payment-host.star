import { Payment } from "./match-named-variant.star";

script fn total_payment(payment: Payment) -> i64 {
    match payment {
        Payment::Invoice { amount, fee } => {
            amount + fee
        },
        Payment::Waived => {
            0
        },
    }
}
