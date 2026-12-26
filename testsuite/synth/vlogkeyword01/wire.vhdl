entity wire is port (input, reg : in bit; output : out bit); end;
architecture a of wire is signal assign : bit; begin assign <= input and reg; output <= assign; end;
