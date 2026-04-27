#Processing 2025 TM Data

#Reading in TM25
NCAA25 <- read.csv("TMNCAA25.csv")


#Fix Data Leakage 
NCAA25$Year <- substr(NCAA25$Date, 1, 4) 
NCAA25$Year <- as.integer(NCAA25$Year)

NCAA25 <- NCAA25 %>% 
  filter(Year == 2025 )

#Check for Years
summary(NCAA25$Year)


#Cleaning Data
NCAA25HighConf <- filter(NCAA25,PitchMovementConfidence == "High")

NCAA25Clean <- na.omit(select(NCAA25HighConf, Date,PitchNo,PAofInning,PitchofPA,Pitcher,PitcherId,PitcherThrows,PitcherTeam,Batter,BatterId,
                              BatterSide,BatterTeam,Inning,Top.Bottom,Outs,Balls,Strikes,AutoPitchType,PitchCall,KorBB,TaggedHitType,PlayResult,
                              OnPlay,RunsScored,RelSpeed,VertRelAngle,HorzRelAngle,SpinRate,SpinAxis,Tilt,RelHeight,RelSide,Extension,VertBreak,
                              InducedVertBreak,HorzBreak,ZoneSpeed,VertApprAngle,HorzApprAngle,ZoneTime,pfxx,pfxz,x0,y0,z0,vx0,vy0,vz0,ax0,ay0,
                              az0,GameID,EffectiveVelo,SpeedDrop,Year))

#Add in SSW calculation

#SSW Function
SSW <- function(pfxx, pfxz, SpinAxis){
  inSA <- atan2(pfxz,pfxx) * 180/pi + 90
  inSA <- ifelse(inSA < 0, inSA + 360, inSA)
  SADiff <- SpinAxis - inSA
  SADiff <- ifelse(SADiff > 180, SADiff - 360, SADiff)
  SADiff <- ifelse(SADiff < -180, SADiff + 360, SADiff)
  return(SADiff)
}

#Apply SSW function to the dataset
NCAA25Clean$SeamShiftedWakeEffect <- mapply(SSW, NCAA25Clean$pfxx, NCAA25Clean$pfxz, NCAA25Clean$SpinAxis)

#Mirror Lefty Values (This is where it got scary)
i <- 1 
for (i in 1:nrow(NCAA25Clean)) {
  if (NCAA25Clean$PitcherThrows[i] == "Left") {
    NCAA25Clean$HorzRelAngle[i] <- NCAA25Clean$HorzRelAngle[i] * -1
    NCAA25Clean$RelSide[i] <- NCAA25Clean$RelSide[i] * -1
    NCAA25Clean$HorzBreak[i] <- NCAA25Clean$HorzBreak[i] * -1
  }
}



#Create run values
NCAA25Clean$NewStrike = NA
NCAA25Clean$NewBall = NA
NCAA25Clean$NewOuts = NA


NCAA25Clean$NewStrike <- NCAA25Clean$Strikes
NCAA25Clean$NewBall <- NCAA25Clean$Balls
NCAA25Clean$NewOuts <-NCAA25Clean$Outs

NCAA25Clean <- NCAA25Clean %>% 
  rename(
    begin_Strike = Strikes,
    begin_Ball = Balls,
    begin_Outs = Outs,
    end_Strike = NewStrike,
    end_Ball = NewBall,
    end_Outs = NewOuts
  )

#Create RE before and after the pitch

simple_RE <- NCAA25Clean %>% 
  group_by(GameID, Inning, Top.Bottom) %>% 
  mutate(
    cumulative_runs = cumsum(RunsScored),
    total_runs = max(cumulative_runs),
    runs_remaining = total_runs - cumulative_runs
  ) %>% 
  ungroup() %>% 
  filter(begin_Ball < 4, begin_Strike < 3, begin_Outs < 3) %>% 
  group_by(begin_Ball,begin_Strike, begin_Outs) %>% 
  summarise(
    run_expectancy = round(mean(runs_remaining, na.rm = TRUE), 2))

i <- 1
for (i in 1:nrow(NCAA25Clean)) {
  if(NCAA25Clean$OutsOnPlay[i] == 1){NCAA25Clean$end_Outs[i] <- NCAA25Clean$begin_Outs[i] + 1}
}
i <- 1
for (i in 1:nrow(NCAA25Clean)) {
  if (NCAA25Clean$PitchCall[i] == "StrikeCalled") {
    NCAA25Clean$end_Strike[i] <- NCAA25Clean$end_Strike[i] + 1
  } else if (NCAA25Clean$PitchCall[i] %in% c("BallCalled", "BallinDirt", "BallIntentional")) {
    NCAA25Clean$end_Ball[i] <- NCAA25Clean$end_Ball[i] + 1
  } else if (NCAA25Clean$PitchCall[i] == "BattersInterference") {
    NCAA25Clean$end_Ball[i] <- 0
    NCAA25Clean$end_Strike[i] <- 0
  } else if (NCAA25Clean$PitchCall[i] %in% c("FoulBall", "FoulBallFieldable", "FoulBallNotFieldable")) {
    if (NCAA25Clean$begin_Strike[i] < 2) {
      NCAA25Clean$end_Strike[i] <- NCAA25Clean$end_Strike[i] + 1
    }
  } else if (NCAA25Clean$PitchCall[i] %in% c("HitByPitch", "InPlay")) {
    NCAA25Clean$end_Strike[i] <- 0
    NCAA25Clean$end_Ball[i] <- 0
  } else if (NCAA25Clean$PitchCall[i] == "StrikeSwinging") {
    NCAA25Clean$end_Strike[i] <- NCAA25Clean$end_Strike[i] + 1
  }
  
  if (NCAA25Clean$end_Strike[i] == 3) {
    NCAA25Clean$end_Strike[i] <- 0
    NCAA25Clean$end_Ball[i] <- 0
    NCAA25Clean$end_Outs[i] <- NCAA25Clean$end_Outs[i] + 1
  }
  
  if (NCAA25Clean$end_Ball[i] == 4) {
    NCAA25Clean$end_Ball[i] <- 0
    NCAA25Clean$end_Strike[i] <- 0
  }
}



NCAA25Clean <- left_join(NCAA25Clean,simple_RE, by = join_by(begin_Strike,begin_Ball,begin_Outs))

simple_RE <- simple_RE %>% 
  rename(
    end_Strike = begin_Strike,
    end_Ball = begin_Ball,
    end_Outs = begin_Outs,
  )


NCAA25Clean <- left_join(NCAA25Clean,simple_RE, by = join_by(end_Strike,end_Ball,end_Outs))

i <- 1
for (i in 1:nrow(NCAA25Clean)) {
  if(NCAA25Clean$end_Outs[i] == 3){NCAA25Clean$run_expectancy.y[i] <- 0}
}


NCAA25Clean$delta_RE <- NCAA25Clean$run_expectancy.y - NCAA25Clean$run_expectancy.x + NCAA25Clean$RunsScored
NCAA25Clean <- data.frame(NCAA25Clean)


PitchCallVis <- aggregate(delta_RE ~ PitchCall, data = NCAA25Clean, FUN = mean,na.rm = TRUE)


NCAA25Clean <- NCAA25Clean[!is.na(NCAA25Clean$delta_RE), ]


write.csv(NCAA25Clean,file="NCAA25Clean.csv",row.names=FALSE)
