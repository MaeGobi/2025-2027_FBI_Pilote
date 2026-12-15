%% Goal: calculate:
% 1. The probability that the model observer will perceive a "common cause" for a
% given VT stim
% 2. The corresponding perceived self-location in response to this stimulation 

    % K as a decision rule varies with prior probability and uncertainty

function output = modelprediction_BCI_SelfLoc(s, Psame, Lsigma, LsigmaS, Pavatar, Preal)
 
Sigma=exp(Lsigma); % measurment uncertainty at a given velocity
SigmaS=exp(LsigmaS); % source uncertainty


K = 2 * (Sigma^2*(Sigma^2+SigmaS^2)/SigmaS^2) * (log(Psame/(1-Psame)) + (1/2)*log((Sigma^2+SigmaS^2)/Sigma^2));

if K<0
    pC1givens=0;
else
    pC1givens=normcdf(sqrt(K), s, Sigma)-normcdf(-sqrt(K), s, Sigma);
end


perc_self_loc=pC1givens'.*Pavatar + (1-pC1givens)'.*Preal;


%output = [pC1givens, perc_self_loc];
output = perc_self_loc;