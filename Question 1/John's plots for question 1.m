%simulated data copy-pasted from R
trials = [1e2, 3e2, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5, 1e6, 3e6, 1e7, 3e7, 1e8]

pValue = [0.09000000, 0.09333333, 0.09200000, 0.10433333, ...
    0.11000000, 0.10816667, 0.11203000, 0.10998000, ...
    0.11090200, 0.11053100, 0.11035390, 0.11029390, ...
    0.11031481];

residuals = [2.035613e-02, 1.702280e-02, 1.835613e-02, 6.022796e-03, ...
    3.561292e-04, 2.189463e-03, 1.673871e-03, 3.761292e-04, ...
    5.458708e-04, 1.748708e-04, 2.229186e-06, 6.222919e-05, ...
    4.131919e-05];
%Exact analytical pvalue from X~Bin(22,0.31)
exact = 0.1103561;
exactline = exact*ones(size(trials))
%Plot p values with increasing number of trials
loglog(trials, pValue, '-o', 'LineWidth', 2)
hold on
loglog(trials,exactline,"r", 'LineWidth', 2)
grid on
legend("p-value of simulation with n trials","Exact significance level = 0.1103561", ...
    'Location', 'best',fontsize=30)
%Plotting absolute errors
xlabel("Number of Trials",FontSize=30)
ylabel("p-value",fontsize=30)
figure;
loglog(trials, residuals, '-o','LineWidth', 2); 
hold on
%sqrt(exact*(1-exact)./trials is standard error for binomial [p(1-p)/n] with 
%p=exact, n=trials
loglog(trials, sqrt(exact*(1-exact)./trials), 'r', 'LineWidth', 2)
xlabel('Number of simulations',fontsize=30)
ylabel('Absolute error',fontsize=30)
legend('Observed error', 'Standard error', 'Location', 'best',fontsize=30)
grid on
