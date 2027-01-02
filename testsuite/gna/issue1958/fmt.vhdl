entity fmt is
end fmt;

architecture behav of fmt is
begin
  process
  begin
    if true then
        `if VHDL_VERSION >= "2008" then
        report "a";
        `else -- Comment
        this text is not changed
        `end if
          report "b";
    end if;
    wait;
  end process;
end behav;

                    `if VHDL_VERSION < "2008" then
   neither is this one
  `elsif TOOL_NAME = "other" then /* A comment
     */ `else
 `end if -- Comment
`if VHDL_VERSION < "2008" then
  nor this one `end if
