clc
clear all
%% Experiment general parameters

Ppt = 1:14;
Participant = {'01','02','03','04','05','06','07', '08', '09', '10', '11', '12', '13', '14'};

n_subjects=length(Ppt);

n_asynchrony=7; 
    Asynchrony = [0; 150; 300; 450; 600; 750; 1000];
n_BallVelocity=2; % V2 versus V4
n_trials=3;    % number of repetition of each condition

Pavatar=2.066*ones(n_subjects,n_asynchrony*n_BallVelocity);
RealPosition=nan(n_subjects,n_asynchrony*n_BallVelocity); 
PerceivedLocation=nan(n_subjects,n_asynchrony*n_BallVelocity); 

%% Behavioral data
% extract the report of the participants
% Plot results per context (aligned versus rotated) and per noise levels


SourceFile='C:\Users\chancel.m\Documents\Collaborations\C. Lopez\MaelysG_PaulK\FBI_delay_for_modelisation.xlsx';
[NUM,~,RAW]=xlsread(SourceFile,1,'A1:F197');
pp=1;

for i=1:14:length(NUM)

PerceivedLocation(pp,1:7)=NUM(i:2:i+13,2)';
PerceivedLocation(pp,8:14)=NUM(i+1:2:i+14,2)';
PerceivedLocation_mean(pp,:)=mean([PerceivedLocation(pp,1:7);PerceivedLocation(pp,8:14)],1);

RealPosition(pp,1:7)=NUM(i:2:i+13,3)';
RealPosition(pp,8:14)=NUM(i+1:2:i+14,3)';
RealPosition_mean(pp,:)=mean([RealPosition(pp,1:7);RealPosition(pp,8:14)],1);
pp=pp+1;
end


%% Plot behavioural data

% 1-individual data

ImageTitle= [char('Reported self-location _ Individual response') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 

for subj=1:length(Ppt)
    % To play with colors 
    % c=uisetcolor

    IndividualData=subplot(2,7,subj);


    % V2 - Green
    plot(Asynchrony(1:7),PerceivedLocation(subj,1:7),'o-','markerfacecolor',[0 0.5 0],'markersize',6,'color', [0 0.5 0],'LineWidth',2);
    hold on;

    % V4 - Red
    plot(Asynchrony(1:7),PerceivedLocation(subj,8:14),'o-','markerfacecolor',[0.5 0 0],'markersize',6,'color', [0.5 0 0],'LineWidth',2);
    hold on;

   % Real position V2- Green dashed
     plot(Asynchrony(1:7),RealPosition(subj,1:7),'--','markerfacecolor',[0 0.5 0],'markersize',6,'color', [0 0.5 0],'LineWidth',1);
     hold on;

    % Real position V4- Red dashed
    plot(Asynchrony(1:7),RealPosition(subj,8:14),'--','markerfacecolor',[0.5 0 0],'markersize',6,'color', [0.5 0 0],'LineWidth',1);
     hold on;

      % Real position V4- Red dashed
    plot(Asynchrony(1:7),Pavatar(subj,1:7),'--','markerfacecolor',[0 0 0],'markersize',6,'color', [0 0 0],'LineWidth',1);
     hold on;

    title(IndividualData, [char('S') char(num2str(subj))])
        xlabel(IndividualData, 'Asynchrony (ms)')
        axis(IndividualData,[-50 1050 -3 4])
        ylabel(IndividualData, 'reported position')
        set(gcf,'color','w')
        set(gca,'box','off')
end

% 2 -individual data all velocity averaged

ImageTitle= [char('Mean reported self-location _ Individual response') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 

for subj=1:length(Ppt)
    % To play with colors 
    % c=uisetcolor

    IndividualData=subplot(2,7,subj);


    % All velocity - Grey
    plot(Asynchrony(1:7),PerceivedLocation_mean(subj,1:7),'o-','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',2);
    hold on;


   % Real position - all velocity - grey dashed
     plot(Asynchrony(1:7),RealPosition_mean(subj,1:7),'--','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',1);
     hold on;



      % Avatar position
    plot(Asynchrony(1:7),Pavatar(subj,1:7),'--','markerfacecolor',[0 0 0],'markersize',6,'color', [0 0 0],'LineWidth',1);
     hold on;

    title(IndividualData, [char('S') char(num2str(subj))])
        xlabel(IndividualData, 'Asynchrony (ms)')
        axis(IndividualData,[-50 1050 -3 4])
        ylabel(IndividualData, 'reported position')
        set(gcf,'color','w')
        set(gca,'box','off')
end


%% Interpolation
AsynchronyReduced = [0; 200; 400; 600; 1000];
PerceivedLocation_mean_int=nan(n_subjects,length(AsynchronyReduced)); 
RealPosition_mean_int=nan(n_subjects,length(AsynchronyReduced)); 

for i=1:14
PerceivedLocation_mean_int(i,:)=[PerceivedLocation_mean(i,1),PerceivedLocation_mean(i,2)*0.33+PerceivedLocation_mean(i,3)*0.67,PerceivedLocation_mean(i,3)*0.67+PerceivedLocation_mean(i,4)*0.33, PerceivedLocation_mean(i,5),PerceivedLocation_mean(i,6)];
RealPosition_mean_int(i,:)=[RealPosition_mean(i,1),RealPosition_mean(i,2)*0.33+RealPosition_mean(i,3)*0.67,RealPosition_mean(i,3)*0.67+RealPosition_mean(i,4)*0.33, RealPosition_mean(i,5),RealPosition_mean(i,6)];

end


% 2 -individual data all velocity averaged

ImageTitle= [char('Mean interpolated reported self-location _ Individual response') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 

for subj=1:length(Ppt)
    % To play with colors 
    % c=uisetcolor

    IndividualData=subplot(2,7,subj);


    % All velocity - Grey
   
    plot(AsynchronyReduced(1:5),PerceivedLocation_mean_int(subj,1:5),'o-','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',2);
   hold on;


   % Real position - all velocity - grey dashed
     plot(AsynchronyReduced(1:5),RealPosition_mean(subj,1:5),'--','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',1);
     hold on;



      % Avatar position
    plot(Asynchrony(1:7),Pavatar(subj,1:7),'--','markerfacecolor',[0 0 0],'markersize',6,'color', [0 0 0],'LineWidth',1);
     hold on;

    title(IndividualData, [char('S') char(num2str(subj))])
        xlabel(IndividualData, 'Asynchrony (ms)')
        axis(IndividualData,[-50 1050 -3 4])
        ylabel(IndividualData, 'reported position')
        set(gcf,'color','w')
        set(gca,'box','off')
end
%% Fit procedure


% Each model has a certain amount of free parameters. We call the vector of parameters Theta. 
% Fitting a model consists in finding the best combination of free parameters to describe each participants individually.
% We use an optimization algorithm (bads) that will maximize the log-likelihood of the model (= minimize the negative log-likelihood)

% To avoid local optimization, we try with different initial sets of parameters n_runs
n_runs = 100; 

% SigmaS is a fixed params (=real standard deviation of our asynchronous stimulations)
SigmaS=std([200;400;600;1000]);



%% Averaged velocities

% Bayesian Causal Inference model for all velocities
%Theta= [Psame, LSigma, LSigmaS, Pavatar];
n_pars = 4; 

% We need to define the range for each parameter
    lb =  [0    -5   log(SigmaS) 2];        % Hard lower bound
    ub =  [0.9  8    log(SigmaS) 4];          % Hard upper bound
    PLB = [0.3  0    log(SigmaS) 2.066];      % Plausible lower bound
    PUB = [0.7  6    log(SigmaS) 3];        % Plausible upper bound

       
mkdir([SourceFile char('Output_BCI_1vel')])
cd([SourceFile char('Output_BCI_1vel')])
BCI_1V_all_min_pars= NaN(length(Ppt), n_pars); BCI_1V_all_min_RSME = NaN(length(Ppt), 1);
X0=[];

 for subj=1:length(Ppt)
 % We organize the response for each participant
 %line 1: V2 | line 2: V4 
    Pperceived = PerceivedLocation_mean_int(subj,:); 
    %Pav = Pavatar(subj,1:7);
    Preal = RealPosition_mean_int(subj,:);
    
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
    
    [BCI_1V_all_min_RSME(subj), idx] = min(BCI_1V_min_RSME);
    BCI_1V_all_min_pars(subj,:) = BCI_1V_min_pars(idx, :);
   
    % We save each individual run to double check later
    BCI_1V_Ind_run= [BCI_1V_min_pars,BCI_1V_min_RSME];
    IndividualRunMatrix= [char('BCI_1V_') char(num2str(n_runs)) char('runs_S') char(num2str(subj))];
        save(IndividualRunMatrix, 'BCI_1V_Ind_run')
 end
BCI_1V_all=[BCI_1V_all_min_pars,BCI_1V_all_min_RSME];
save('BCI_1V_all', 'BCI_1V_all')



%% Plot fit result


% individual data all velocity averaged

ImageTitle= [char('Mean reported self-location _ Individual response') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 

for subj=1:length(Ppt)
    % To play with colors 
    % c=uisetcolor

    IndividualData=subplot(2,7,subj);


    % All velocity - Grey
    plot(AsynchronyReduced(1:5),PerceivedLocation_mean_int(subj,1:5),'o-','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',2);
    hold on;
    plot(AsynchronyReduced(1:5),modelprediction_BCI_SelfLoc(AsynchronyReduced, BCI_1V_all(subj,1), BCI_1V_all(subj,2), BCI_1V_all(subj,3), BCI_1V_all(subj,4), RealPosition_mean_int(subj,1:5)),'o--','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',2);
    hold on;


   % Real position - all velocity - grey dashed
     plot(AsynchronyReduced(1:5),RealPosition_mean_int(subj,1:5),'--','markerfacecolor',[0.5 0.5 0.5],'markersize',6,'color', [0.5 0.5 0.5],'LineWidth',1);
     hold on;



      % Avatar position
    plot(AsynchronyReduced(1:5),BCI_1V_all(subj,4).*ones(1,5),'--','markerfacecolor',[0 0 0],'markersize',6,'color', [0 0 0],'LineWidth',1);
     hold on;

    title(IndividualData, [char('S') char(num2str(subj))])
        xlabel(IndividualData, 'Asynchrony (ms)')
        axis(IndividualData,[-50 1050 -3 4])
        ylabel(IndividualData, 'reported position')
        set(gcf,'color','w')
        set(gca,'box','off')
end




%% Plot the parameter estimated values and NLL
load('BCI_1V_all.mat')
ImageTitle= [char('Model outcome') char('.jpg')];
    figure('name',ImageTitle) 
    set(0, 'DefaultAxesFontSize', 16) 

    Psame=subplot(2,2,1);
    boxplot(BCI_1V_all(:,1))
    title(Psame, 'Psame')
    xlabel(' ')
    set(gcf,'color','w')
        set(gca,'box','off')
        

     Sigma=subplot(2,2,2);
      boxplot(exp(BCI_1V_all(:,2)))
       xlabel(' ')
     title(Sigma, 'Sigma')
     set(gcf,'color','w')
        set(gca,'box','off')
        

      Pavatar=subplot(2,2,3);
       boxplot(BCI_1V_all(:,4))
        xlabel(' ')
      title(Pavatar, 'Perceived avatar position')
      set(gcf,'color','w')
        set(gca,'box','off')
        
    NLL=subplot(2,2,4);
       boxplot(BCI_1V_all(:,5))
        xlabel(' ')
      title(NLL, 'NLL')
        set(gcf,'color','w')
        set(gca,'box','off')