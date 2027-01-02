entity cond is
end cond;

architecture behav of cond is
begin
  process
  begin
    `if VHDL_VERSION = "2019" then
    report "version is 2019";
    `elsif VHDL_VERSION = "2008" then
    report "version is 2008";
    `else
    this isn't VHDL: `foo "unterminated
    "`end if" '"' \`end if\ /* `end if
`end if
    */ `if nested
    -- `end if
`end
    c := '\'; -- see \tmp/*.vhd
    an open string " `end if
    an open identifier \ `end if
    `end if

    `if VHDL_VERSION < "2008" or TOOL_NAME /= "GHDL" or UNDEFINED /= "" then
    report "wrong" severity failure;
    `ELSIF not (TOOL_TYPE > "SIMULATION") and (UNDEFINED < "0") then -- Comment
    `if (TOOL_VENDOR = "" xor TOOL_EDITION = "") xor TOOL_NAME = "?" then
    report "wrong" severity failure;
    `else /* A comment
           on two lines */
    report "nested";
    `end
    `else
    report "wrong" severity failure;
    `end if
    `if TOOL_NAME = "GHDL" xnor TOOL_TYPE = "SIMULATION" then
    report "xnor";
    `end if
    --  A directive can follow something on its line.
    report "same line"; `if TOOL_NAME = "?" then /* 1 */ /* 2 */ -- 3
    wrong `end if
    assert false report "last" severity note;
    wait;
  end process;
end behav;
