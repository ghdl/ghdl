library ieee;
use ieee.std_logic_1164.all;

entity ent is
  port (
    clk : in std_logic;
    rst : in std_logic
  );
end entity;

architecture a1 of ent is
begin
end architecture;

vunit v (ent(a1)) {
  -- Crash, minimal usage of sequence parameter in the body
     sequence Seq1 (sequence x) is x;

  -- Crash, sequence parameter nested in a larger sequence (original use case)
     sequence Seq2 (sequence x) is {[*]; rst = '1'; [*]; x};

  -- Crash, sequence used in a property declaration
     property Seq3 (sequence x) is always {x};

  -- Ok, sequence formal that is not used in the body.
  sequence Seq4 (sequence x) is {[*]; rst = '1'};

  -- Ok, boolean formal used in the body.
  sequence Seq5 (boolean x) is {[*]; rst = '1'; [*]; x};
}
