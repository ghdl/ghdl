entity tooltype is
  port (o : out bit_vector (1 downto 0));
end tooltype;

architecture behav of tooltype is
begin
`if TOOL_TYPE = "SYNTHESIS" then
  o <= "10";
`else
  o <= "01";
`end if
end behav;
