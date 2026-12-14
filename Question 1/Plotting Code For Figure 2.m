% Simulated data copy-pasted from R
trials = [1e2, 3e2, 1e3, 3e3, 1e4, 3e4, 1e5, 3e5, 1e6, 3e6, 1e7, 3e7, 1e8];

pValue = [0.09000000, 0.09333333, 0.09200000, 0.10433333, 0.11000000, 0.10816667, 0.11203000, 0.10998000, 0.11090200, 0.11053100, 0.11035390, 0.11029390, 0.11031481];

% "True" p-value
exact = 0.1103561;
exactline = exact*ones(size(trials));

% Plot p-values with increasing number of trials
loglog(trials, pValue, '-o', 'LineWidth', 3, 'Color', '#44AA99')
hold on
loglog(trials, exactline, "--", 'LineWidth', 3, 'Color', '#882255')
legend({"$p$-value of simulation" + newline + "with $N$ trials", "Exact $p$-value"}, interpreter = "latex")
set(gca, "FontSize", 26)
xlabel("Number of Trials $(N)$", interpreter = "latex")
ylabel("p-value", interpreter = "latex")
title("The $p$-value of simulations with $N$ trials", interpreter = "latex")
