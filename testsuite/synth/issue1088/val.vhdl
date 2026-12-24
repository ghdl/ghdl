entity val is
  port (o : out boolean);
end val;

architecture behav of val is
  constant s : string := "3.33";
begin
  o <= real'value (s) = 3.33;
end behav;
