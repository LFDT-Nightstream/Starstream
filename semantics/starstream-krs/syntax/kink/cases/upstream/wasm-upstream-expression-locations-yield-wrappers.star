fn compact() { yield(); }
fn padded() { yield() ; }
fn continued() { yield(Cap); resume; }
fn expression() { let _ = yield(Cap); }
fn trailing() { yield(Cap, Other,); }
