-- Author: Carter Schonwald. Component/application protocols, not fs equations.
module ErrseqScenarios (scenarios, traceCells, transitionScenario) where
import CScenario
import LocalANF (Symbol(..))

traceCells :: [String]
traceCells=["mapping.wb_err","file_a.f_wb_err","file_b.f_wb_err","mapping.flags"]
base :: [(String,Expr)]
base=[("mapping.wb_err",Word 32 0),("mapping.flags",Word 64 3),
      ("file_a.f_wb_err",Word 32 0),("file_a.f_mapping",Address "mapping"),
      ("file_b.f_wb_err",Word 32 0),("file_b.f_mapping",Address "mapping")]
observe :: String -> String -> Step
observe result file=Call result(External "file_check_and_advance_wb_err")[Address file]
record :: Step
record=Call "record"(External "errseq_set")[Address "mapping.wb_err",Input "error"]
sample :: [Step]
sample=[Call "sample"(External "errseq_sample")[Address "mapping.wb_err"],
        Store "file_b.f_wb_err"(Result "sample")]
-- Sharing one cursor represents the observation consequence of sharing a
-- struct file. It does not claim to reify the open/dup syscalls themselves.
scenario :: [Step] -> Scenario
scenario protocol=Scenario [("error",32)] base protocol
  [("first",32,Result "first"),("second",32,Result "second"),
   ("wb",32,Cell "mapping.wb_err"),("cursor_a",32,Cell "file_a.f_wb_err"),
   ("cursor_b",32,Cell "file_b.f_wb_err")]
questions :: [(String,Predicate)]
questions=[("first_fails",Nonzero(Result "first")),
           ("second_fails",Nonzero(Result "second")),
           ("observations_disagree",Different(Result "first")(Result "second")),
           ("first_eio_second_ok",All[Equal(Result "first")(Word 32 (-5)),Equal(Result "second")(Word 32 0)])]
scenarios :: [(String,Scenario,[(String,Predicate)])]
scenarios=[("shared_cursor",scenario[record,observe "first" "file_a",observe "second" "file_a"],questions),
           ("independent_cursors",scenario[record,observe "first" "file_a",observe "second" "file_b"],questions),
           ("sample_before",scenario([record]++sample++[observe "first" "file_a",observe "second" "file_b"]),questions),
           ("sample_after",scenario([record,observe "first" "file_a"]++sample++[observe "second" "file_b"]),questions)]

-- A finite explorer chooses these actions; each successor is evaluated by
-- the imported code. Sampling plus cursor initialization is one chosen
-- client action, not an assertion of atomicity in the kernel.
transitionScenario :: String -> [Integer] -> Either String Scenario
transitionScenario action state=case state of
  [wb,ca,cb,flags]->do
    protocol<-case action of
      "record_eio"->pure[Call "result"(External "errseq_set")[Address "mapping.wb_err",Word 32 (-5)]]
      "record_enospc"->pure[Call "result"(External "errseq_set")[Address "mapping.wb_err",Word 32 (-28)]]
      "observe_a"->pure[observe "result" "file_a"]
      "observe_b"->pure[observe "result" "file_b"]
      "sample_b"->pure[Call "result"(External "errseq_sample")[Address "mapping.wb_err"],
                       Store "file_b.f_wb_err"(Result "result")]
      _->Left("unknown transition action: "++action)
    let replacements=zip traceCells[Word 32 wb,Word 32 ca,Word 32 cb,Word 64 flags]
        cells=[(name,maybe original id(lookup name replacements)) | (name,original)<-base]
    pure(Scenario [] cells protocol [])
  _->Left "transition state needs wb,cursorA,cursorB,flags"
