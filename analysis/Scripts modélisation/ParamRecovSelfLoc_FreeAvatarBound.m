%% Self-loc parameter recovery
SourceFile='C:\Users\chancel.m\Documents\Collaborations\C. Lopez\MaelysG_PaulK\';
%% Step 1: To generate random initial parameters
n_initial = 50; 
SigmaS=std([200;400;600;1000]);
n_pars = 4; 
AsynchronyReduced = [0; 200; 400; 600; 1000];
n_AsynchronyReduced=length(AsynchronyReduced);

 % Random initial set of params (careful: we fit log(sigma) not sigma)
    XS(:,1)   = 0.4 + 0.4 * rand(n_initial,1);
    XS(:,2)   = log(400 * rand(n_initial,1)); 
    XS(:,3)   = log(SigmaS);     
    XS(:,4)   = 2.066 + 2* rand(n_initial,1);

%% Step 2: To simulate responses according to these parameters

ImageTitle= [char('Simulated individual responses') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 
PperceivedSim=NaN(n_initial, n_AsynchronyReduced);

for subj=1:n_initial
      IndividualData=subplot(5,10,subj);


    % All velocity - Grey
    plot(AsynchronyReduced(1:5),modelprediction_BCI_SelfLoc(AsynchronyReduced, XS(subj,1), XS(subj,2), XS(subj,3), XS(subj,4), -1.66),'o','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',2);
    hold on;
    PperceivedSim(subj,:)=modelprediction_BCI_SelfLoc(AsynchronyReduced, XS(subj,1), XS(subj,2), XS(subj,3), XS(subj,4), -1.66);

    % Avatar position
    plot(AsynchronyReduced(1:5),XS(subj,4).*ones(1,5),'--','markerfacecolor',[0 0 0],'markersize',6,'color', [0 0 0],'LineWidth',1);
     

    title(IndividualData, [char('S') char(num2str(subj))])
        xlabel(IndividualData, 'Asynchrony (ms)')
        axis(IndividualData,[-50 1050 -3 4])
        ylabel(IndividualData, 'reported position')
        set(gcf,'color','w')
        set(gca,'box','off')
end


%% Step 3: Fit the model on the new data

n_runs = 100; 

% We need to define the range for each parameter
    lb =  [0    -5   log(SigmaS) 2];        % Hard lower bound
    ub =  [0.9  8    log(SigmaS) 4];          % Hard upper bound
    PLB = [0.3  0    log(SigmaS) 2.066];      % Plausible lower bound
    PUB = [0.7  6    log(SigmaS) 3];        % Plausible upper bound

       
mkdir([SourceFile char('Output_BCI_simulated')])
cd([SourceFile char('Output_BCI_simulated')])
BCI_Sim_all_min_pars= NaN(n_initial, n_pars); BCI_Sim_all_min_RSME = NaN(n_initial, 1);
X0=[];

 for subj=1:n_initial
 % We organize the response for each participant
 %line 1: V2 | line 2: V4 
    Pperceived = PperceivedSim(subj,:); 
    Preal = -1.66*ones(n_initial);
    
    RMSEwithdata = @(pars) NLL_BCI_1V(pars, AsynchronyReduced, Preal, Pperceived);
    
    
    % Random initial set of params (careful: we fit log(sigma) not sigma)
    X0(:,1)   = 0.3 + 0.4 * rand(n_runs,1);
    X0(:,2)   = log(200 * rand(n_runs,1)); 
    X0(:,3)   = log(SigmaS);     
    X0(:,4)   = 2.066 + 0.1 * rand(n_runs,1);    
   
    
   % We want to select the set of estimated parameters corresponding to the minimum NLL
    BCI_1V_min_pars = NaN(n_runs, n_pars); 
    BCI_1V_min_RSME  = NaN(n_runs,1);
    
   for run = 1:n_runs
   [min_pars, min_NLL] = bads(RMSEwithdata, X0(run,:),lb,ub,PLB,PUB);
    BCI_1V_min_RSME(run)    = min_NLL;
    BCI_1V_min_pars(run,:) = min_pars;
    end
    
    [BCI_Sim_all_min_RSME(subj), idx] = min(BCI_1V_min_RSME);
    BCI_Sim_all_min_pars(subj,:) = BCI_1V_min_pars(idx, :);
   
    % We save each individual run to double check later
    BCI_Sim_Ind_run= [BCI_1V_min_pars,BCI_1V_min_RSME];
    IndividualRunMatrix= [char('BCI_Sim_') char(num2str(n_runs)) char('runs_S') char(num2str(subj))];
        save(IndividualRunMatrix, 'BCI_Sim_Ind_run')
 end
BCI_Sim_all=[BCI_Sim_all_min_pars,BCI_Sim_all_min_RSME];
save('BCI_Sim_all', 'BCI_Sim_all')


%% Step 4: compare initialand recovered parameters. 

ImageTitle= [char('Initial versus Recovered parameters') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 

    Psame=subplot(1,3,1);
    plot(XS(:,1),BCI_Sim_all(:,1),'ok','markersize',6);
    hold on
    plot([0;1],[0;1],'k--')
    title(Psame, 'Psame')
        xlabel(Psame, 'Initial')
        ylabel(Psame, 'Recovered')

     Sigma=subplot(1,3,2);
      plot(exp(XS(:,2)),exp(BCI_Sim_all(:,2)),'ok','markersize',6);
    hold on
    plot([exp(-6);exp(6)],[exp(-6);exp(6)],'k--')
     title(Sigma, 'Sigma')
        xlabel(Sigma, 'Initial')
        ylabel(Sigma, 'Recovered')

      Pavatar=subplot(1,3,3);
       plot(XS(:,4),BCI_Sim_all(:,4),'ok','markersize',6);
    hold on
    plot([2;5],[2;5],'k--')
      title(Pavatar, 'Perceived avatar position')
        xlabel(Pavatar, 'Initial')
        ylabel(Pavatar, 'Recovered')

        set(gcf,'color','w')
        set(gca,'box','off')
     