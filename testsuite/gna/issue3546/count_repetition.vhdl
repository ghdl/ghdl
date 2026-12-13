library ieee;
use ieee.std_logic_1164.all;

entity repetition_count is
  -- generic (Count_g : positive := 4);
  port (Clk, A, B : in std_logic);
end entity;

architecture a of repetition_count is
  constant Count_g : positive := 4;
    constant Count_c : natural := 3;
    constant Gen_c   : natural := Count_g;
    constant Expr_c  : natural := Count_g + 1;
begin
    default clock is rising_edge(Clk);

    -----------------------------------------------------------------------------------------------
    -- Consecutive repetition: A[*N]
    -----------------------------------------------------------------------------------------------
    -- Accepted
    assert always {A[*2]}                      |=> B;
    assert always {A[*2 to 3]}                 |=> B;
    assert always {A[*Count_c]}                |=> B;
    assert always {A[*0 to Count_c]}           |=> B;
    assert always {A[*1 to Count_c]}           |=> B;
    assert always {A[*Count_c to 5]}           |=> B;
    assert always {A[*Count_c to Count_c + 1]} |=> B;

    -- Rejected with "error: expression must be locally static" (see issue #3545)
    assert always {A[*Count_g]}                |=> B;
    assert always {A[*1 to Count_g]}           |=> B;
    assert always {A[*Count_g to 5]}           |=> B;
    assert always {A[*Count_g to Count_g + 1]} |=> B;
    assert always {A[*Gen_c]}                  |=> B;
    assert always {A[*Expr_c]}                 |=> B;
    assert always {A[*Count_g * 2]}            |=> B;
    assert always {A[*(2 * 2)]}                |=> B;

    -----------------------------------------------------------------------------------------------
    -- Non-consecutive repetition: A[=N]
    -----------------------------------------------------------------------------------------------
    -- Accepted: literals only
    assert always {A[=2]}                      |=> B;
    assert always {A[=2 to 3]}                 |=> B;

    -- Crash: ASSERTION_ERROR "no field Value"
    assert always {A[=Count_c]}                |=> B;
    assert always {A[=0 to Count_c]}           |=> B;
    assert always {A[=1 to Count_c]}           |=> B;
    assert always {A[=Count_c to 5]}           |=> B;
    assert always {A[=Count_c to Count_c + 1]} |=> B;
    assert always {A[=Count_g]}                |=> B;
    assert always {A[=1 to Count_g]}           |=> B;
    assert always {A[=Count_g to 5]}           |=> B;
    assert always {A[=Count_g to Count_g + 1]} |=> B;
    assert always {A[=Gen_c]}                  |=> B;
    assert always {A[=Expr_c]}                 |=> B;
    assert always {A[=Count_g * 2]}            |=> B;
    assert always {A[=(2 * 2)]}                |=> B;

    -----------------------------------------------------------------------------------------------
    -- Non-consecutive goto repetition: A[->N]
    -----------------------------------------------------------------------------------------------
    -- Accepted: literals only
    assert always {A[->2]}                     |=> B;
    assert always {A[->2 to 3]}                |=> B;

    -- Crash: ASSERTION_ERROR "no field Value"
    -- Even a constant initialised from a literal crashes.
    assert always {A[->Count_c]}               |=> B;
    assert always {A[->0 to Count_c]}          |=> B;
    assert always {A[->1 to Count_c]}          |=> B;
    assert always {A[->Count_c to 5]}          |=> B;
    assert always {A[->Count_c to Count_c + 1]} |=> B;
    assert always {A[->Count_g]}               |=> B;
    assert always {A[->1 to Count_g]}          |=> B;
    assert always {A[->Count_g to 5]}          |=> B;
    assert always {A[->Count_g to Count_g + 1]} |=> B;
    assert always {A[->Gen_c]}                 |=> B;
    assert always {A[->Expr_c]}                |=> B;
    assert always {A[->Count_g * 2]}           |=> B;
    assert always {A[->(2 * 2)]}               |=> B;

end architecture;
