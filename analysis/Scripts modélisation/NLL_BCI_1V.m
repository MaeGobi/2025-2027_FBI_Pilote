function output = NLL_BCI_1V(pars, s_unique, Preal, Pperceived)

% Initial sets of parameters 
% (I allow a different uncertainty for the different velocities)
Psame    = pars(1); % Prior probability of a comon cause for vision and touch not influenced by the bodily context
Lsigma_V = pars(2); % Log of uncertainty 
LsigmaS  = pars(3); % Log of uncertainty affecting the source (tested asynchrony range)
Pavatar = pars(4); % perceived position of the avatar

prediction = NaN(size(Pperceived));


    for i = 1:length(Pperceived)   % i'th stimulus
        s_i = s_unique(i);

       
                prediction(i) = modelprediction_BCI_SelfLoc(s_i, Psame, Lsigma_V, LsigmaS, Pavatar, Preal(i));
 
            
        
    end

output = sum(rmse(Pperceived,prediction));
%output =  sqrt(sum(sum((Pperceived - prediction)^2))/14) ; %%% Least squared error

