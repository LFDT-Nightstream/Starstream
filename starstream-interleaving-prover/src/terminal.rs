use neo_math::F;
use p3_field::PrimeCharacteristicRing;

use crate::{
    Unsatisfied,
    ccs::layout::*,
    ivc_state::{CoroutineId, TxPhase},
};

pub(crate) enum TerminalClaim {
    Execution,
    Transaction { commitment: [F; 4] },
}

impl TerminalClaim {
    pub(crate) fn check(&self, value: impl Fn(usize) -> F) -> Result<(), Unsatisfied> {
        check_execution_end(
            value(COL_CALL_SP_AFTER),
            value(COL_CURR_AFTER),
            COL_PENDING_VALUE_AFTER.map(&value),
        )?;
        if value(COL_INSTANCE_DEPTH_AFTER) != F::ZERO {
            return Err(Unsatisfied::TerminalInstanceStackNotEmpty {
                actual: value(COL_INSTANCE_DEPTH_AFTER),
            });
        }
        let phase = match self {
            Self::Execution => TxPhase::Running,
            Self::Transaction { .. } => TxPhase::Finished,
        };
        if value(COL_TX_PHASE_AFTER) != F::new(phase as u64) {
            return Err(Unsatisfied::TransactionStatement);
        }
        if let Self::Transaction { commitment } = self
            && COL_IO_AFTER.map(value) != *commitment
        {
            return Err(Unsatisfied::TransactionCommitment);
        }
        Ok(())
    }
}

pub(crate) fn check_execution_end(sp: F, curr: F, result: [F; 4]) -> Result<(), Unsatisfied> {
    if curr != CoroutineId::Coord(0).field() {
        return Err(Unsatisfied::TerminalCoroutineNotContext { actual: curr });
    }
    if sp != F::ONE {
        return Err(Unsatisfied::TerminalCallStack { actual: sp });
    }
    if result != [F::ZERO; 4] {
        return Err(Unsatisfied::TerminalResultNotUnit);
    }
    Ok(())
}
