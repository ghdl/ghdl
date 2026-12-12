library ieee;
use ieee.std_logic_1164.all;

entity cannot_fail is
  port (Clk, G, B : in std_logic);
end entity;

architecture a of cannot_fail is
begin
    default clock is rising_edge(Clk);

    -- Accepted: properties that can fail
    assert always {G = '1'; G = '1'} |=> B = '1';
    assert always {G = '1'; G = '1'} |=> {B = '1'; [*]};

    -- Accepted: properties that can't fail and trigger -Wuseless
    assert {G = '1'[*1 to 2]}  |-> {[*]};
    assert {G = '1'[*]}        |-> {[*]};
    assert {G = '1'[+]}        |-> {[*]};
    assert {G = '1'[=1]}       |-> {[*]};
    assert {G = '1'[=1 to 2]}  |-> {[*]};
    assert {G = '1'[->1]}      |-> {[*]};
    assert {G = '1'[->1 to 2]} |-> {[*]};
    assert always (G = '1')    |=> {[*]; B = '1'};
    assert always {G = '1'}    |=> {[*]; B = '1'};
    assert {G = '1'}           |=> {B = '1'[=2]};
    assert {G = '1'}           |=> {B = '1'[->2]};

    -- Accepted: property that can't fail but don't trigger -Wuseless
    assert {G = '1'; G = '1'} |-> true;
    
    -- Crash
    assert {G = '1'; G = '1'}          |-> {[*]};
    assert always {G = '1'; G = '1'}   |-> {[*]};
    assert {G = '1'; G = '1'}          |=> {[*]};
    assert {G = '1'; G = '1'; G = '1'} |-> {[*]};
    assert {G = '1'[*2]}               |-> {[*]};
    assert {G = '1'; G = '1'}          |=> {[*3]};
    assert {G = '1'; G = '1'}          |-> {[*0]};
    assert {G = '1'; G = '1'}          |-> {[*0 to 2]};
    assert {G = '1'; G = '1'}          |-> {true[*]};
    assert {G = '1'; G = '1'}          |=> {B = '1'[*]};
    assert {G = '1'; G = '1'}          |=> {[*]; B = '1'};
    assert {G = '1'; G = '1'}          |=> {[+]; B = '1'};
    assert {G = '1'[=2]}               |=> {[*]};
    assert {G = '1'[=3]}               |=> {[*]};
    assert {G = '1'[=2 to 3]}          |=> {[*]};
    assert {G = '1'[->2]}              |-> {[*]};
    assert {G = '1'[->3]}              |-> {[*]};
    assert {G = '1'[->2 to 3]}         |-> {[*]};
    assert {G = '1'; G = '1'[->1]}     |-> {[*]};
    assert {G = '1'; G = '1'}          |=> {B = '1'[=2]};
    assert {G = '1'; G = '1'}          |=> {B = '1'[->2]};
    assert {G = '1'; G = '1'}          |=> {B = '1'[->1 to 2]};
    assert {G = '1'[->2]}              |=> {B = '1'[->2]};
    assert {G = '1'[*2 to 3]}          |-> {[*]};
    assert {G = '1'[*3]}               |-> {[*]};
    assert {[*2]; G = '1'}             |-> {[*]};
    assert {G = '1'; [*1]}             |-> {[*]};

end architecture;
