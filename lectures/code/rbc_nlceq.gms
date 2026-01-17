$title RBC Model with Investment Constraint - NLCEQ Method

*=============================================================================
* 1. DEFINITIONS AND PARAMETERS
*=============================================================================

sets
    t            time periods                    /0*100/
    i            grid points for capital         /1*21/
    j            grid points for technology      /1*11/
    deg_k        degree in k dimension           /0*4/
    deg_A        degree in A dimension           /0*4/
;

scalars
    beta        discount factor                 /0.96/
    alpha       capital share                   /0.36/
    delta       depreciation rate               /0.1/
    rho         persistence of technology       /0.9/
    sigma       std dev of technology shock     /0.04/
    phi         investment constraint fraction  /0.9/
    gamma       risk aversion                   /2.0/
    T_horizon   approximation horizon           /50/
;

* Steady State Calculations
scalars k_ss, I_ss, c_ss, y_ss;

k_ss = ((1/beta - 1 + delta) / alpha) ** (1/(alpha-1));
I_ss = delta * k_ss;
y_ss = k_ss ** alpha;
c_ss = y_ss - I_ss;

* Display to check values in listing file
display k_ss, I_ss, c_ss, y_ss;

* Grid Setup
parameters
    k_grid(i)   capital grid points
    A_grid(j)   technology grid points
    k_min, k_max, A_min, A_max
;

k_min = 0.7 * k_ss;
k_max = 1.3 * k_ss;
A_min = exp(-3*sigma/sqrt(1-rho*rho));
A_max = exp( 3*sigma/sqrt(1-rho*rho));

* Chebyshev nodes
k_grid(i) = k_ss + 0.5*(k_max - k_min) * cos(pi*(2*ord(i)-1)/(2*card(i)));
A_grid(j) = 1 + 0.5*(A_max - A_min) * cos(pi*(2*ord(j)-1)/(2*card(j)));

* Data Holders
parameters
    V_data(i,j)      value function data
    c_data(i,j)      optimal consumption policy
    I_data(i,j)      optimal investment policy
    k_init           initial capital holder
    A_init           initial technology holder
;

* Initialize these to safe defaults to prevent "Unassigned" warnings
k_init = k_ss;
A_init = 1.0;

* Fitting Holders
parameters
    coef_c(deg_k,deg_A), coef_I(deg_k,deg_A)
    T_k(i,deg_k), T_A(j,deg_A)
    z_k(i), z_A(j)
;

* Error Checking Holders
parameters
    euler_error(i,j)
    c_curr, c_next, k_next, A_next, mpk_next
    z_k_next, z_A_next
    T_k_next(deg_k), T_A_next(deg_A)
;

*=============================================================================
* 2. MODEL SPECIFICATION
*=============================================================================

positive variables
    k(t), c(t), Inv(t), y(t), A(t)
;

variable Welfare;

equations
    eq_welfare, eq_resource(t), eq_capital(t), eq_production(t),
    eq_tech(t), eq_Inv_lb(t), eq_init_k, eq_init_A
;

eq_welfare..
    Welfare =e= sum(t$(ord(t) le T_horizon),
                    beta**(ord(t)-1) * (
                        (c(t)**(1-gamma) - 1)/(1-gamma)$(gamma ne 1)
                      + log(c(t))$(gamma eq 1)
                    )
                )
              + beta**T_horizon * (
                    (c_ss**(1-gamma) - 1)/(1-gamma)$(gamma ne 1)
                  + log(c_ss)$(gamma eq 1)
                ) / (1-beta);

eq_resource(t)$(ord(t) le T_horizon)..
    c(t) + Inv(t) =e= y(t);

eq_capital(t)$(ord(t) lt T_horizon)..
    k(t+1) =e= (1-delta)*k(t) + Inv(t);

eq_production(t)$(ord(t) le T_horizon)..
    y(t) =e= A(t) * k(t)**alpha;

eq_tech(t)$(ord(t) lt T_horizon)..
    log(A(t+1)) =e= rho * log(A(t));

eq_Inv_lb(t)$(ord(t) le T_horizon)..
    Inv(t) =g= phi * I_ss;

eq_init_k.. k('0') =e= k_init;
eq_init_A.. A('0') =e= A_init;

model rbc_nlceq /all/;

* Model for Curve Fitting
variables fit_c(deg_k,deg_A), SSE_c;
equations eq_SSE_c;

eq_SSE_c..
    SSE_c =e= sum((i,j),
        sqr(c_data(i,j) - sum((deg_k,deg_A), fit_c(deg_k,deg_A)*T_k(i,deg_k)*T_A(j,deg_A)))
    );

model m_fit_c /eq_SSE_c/;

*=============================================================================
* 3. SOLVE PHASE 1: NLCEQ DATA GENERATION
*=============================================================================

option nlp = conopt;
option solprint = off;
option limrow=0, limcol=0;

* Set bounds globally first
k.lo(t) = 0.1 * k_ss;
c.lo(t) = 0.01 * c_ss;
Inv.lo(t) = 0.01 * I_ss;
y.lo(t) = 0.1 * y_ss;
A.lo(t) = 0.5; A.up(t) = 2.0;

loop((i,j),
    k_init = k_grid(i);
    A_init = A_grid(j);

    *--- WARM START (FIXED) ---
    * Explicit semicolons and safe ordering
    k.l(t) = k_init;
    A.l(t) = A_init * rho**(ord(t)-1);

    * Derive other variables from state guess
    y.l(t) = A.l(t) * k.l(t)**alpha;
    c.l(t) = c_ss;
    Inv.l(t) = I_ss;

    solve rbc_nlceq using nlp maximizing Welfare;

    V_data(i,j) = Welfare.l;
    c_data(i,j) = c.l('0');
    I_data(i,j) = Inv.l('0');
);

*=============================================================================
* 4. SOLVE PHASE 2: FITTING POLICY FUNCTIONS
*=============================================================================

* Normalize grid
z_k(i) = 2*(k_grid(i) - k_min)/(k_max - k_min) - 1;
z_A(j) = 2*(A_grid(j) - A_min)/(A_max - A_min) - 1;

* Calculate Chebyshev Basis
* Capital
T_k(i,'0') = 1;
T_k(i,'1') = z_k(i);
loop(deg_k$(ord(deg_k) > 2),
    T_k(i,deg_k) = 2*z_k(i)*T_k(i,deg_k-1) - T_k(i,deg_k-2);
);

* Technology
T_A(j,'0') = 1;
T_A(j,'1') = z_A(j);
loop(deg_A$(ord(deg_A) > 2),
    T_A(j,deg_A) = 2*z_A(j)*T_A(j,deg_A-1) - T_A(j,deg_A-2);
);

* Fit Consumption Policy
fit_c.l(deg_k,deg_A) = 0;
fit_c.l('0','0') = c_ss;
solve m_fit_c using nlp minimizing SSE_c;
coef_c(deg_k,deg_A) = fit_c.l(deg_k,deg_A);

display coef_c;

*=============================================================================
* 5. VALIDATION: EULER ERRORS
*=============================================================================

loop((i,j),
    c_curr = c_data(i,j);
    k_next = (1-delta)*k_grid(i) + I_data(i,j);
    A_next = A_grid(j)**rho;

    * Normalize Next State
    z_k_next = 2*(k_next - k_min)/(k_max - k_min) - 1;
    z_A_next = 2*(A_next - A_min)/(A_max - A_min) - 1;

    * Clamp to bounds
    z_k_next = max(-1, min(1, z_k_next));
    z_A_next = max(-1, min(1, z_A_next));

    * Basis at Next State
    T_k_next('0') = 1;
    T_k_next('1') = z_k_next;
    loop(deg_k$(ord(deg_k) > 2),
        T_k_next(deg_k) = 2*z_k_next*T_k_next(deg_k-1) - T_k_next(deg_k-2);
    );

    T_A_next('0') = 1;
    T_A_next('1') = z_A_next;
    loop(deg_A$(ord(deg_A) > 2),
        T_A_next(deg_A) = 2*z_A_next*T_A_next(deg_A-1) - T_A_next(deg_A-2);
    );

    * Predict c_next
    c_next = sum((deg_k,deg_A), coef_c(deg_k,deg_A)*T_k_next(deg_k)*T_A_next(deg_A));
    c_next = max(0.01*c_ss, c_next);

    mpk_next = 1 - delta + alpha * A_next * k_next**(alpha-1);

    * Euler Error
    euler_error(i,j) = abs(1 - beta * (c_next/c_curr)**(-gamma) * mpk_next);
);

display euler_error;
