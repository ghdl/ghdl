// Verilog operators.
module vlog04 (a, b, r);
  input signed [3:0] a, b;
  output [13:0] r;
  wire [3:0] ua, ub;

  assign ua = a;
  assign ub = b;

  assign r[0] = a <= b;
  assign r[1] = a > b;
  assign r[2] = a >= b;
  assign r[3] = a === b;
  assign r[4] = a !== b;
  assign r[5] = ~&a;
  assign r[6] = ~^a;
  assign r[7] = ^~a;
  assign r[8] = a / b == 2;
  assign r[9] = a % b == -1;
  assign r[10] = ua % ub == 1;
  assign r[11] = -a == b;
  assign r[12] = (a ~^ b) == 4'b0110;
  assign r[13] = (a ^~ b) == 4'b1001;
endmodule
