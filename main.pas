unit main;

interface

uses
  Windows, Messages, SysUtils, Variants, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, Grids, TeEngine, Series, ExtCtrls, TeeProcs, Chart,
  Buttons, ComCtrls, Unit_zero_varible, ADODB, DB,PPI_module, PIP_module,
  PIR_module,Work_with_file_module,OBJECT_module, jpeg,  PI_module,halfPI_module, PIDDD_module,
  Menus, Unit_parametrs_control, Unit_parametrs_objectl, Unit_parametrs_modeling,
  Unit_type_modeling_sensitive, Unit_kritery_ostanova, Unit_kritery_optimization,
  Unit_extrapolyciy, math;

type
  Tmain_form = class(TForm)
    Edit1: TEdit;
    ADOConnection1: TADOConnection;
    ADODataSet1: TADODataSet;
    ADOTable1: TADOTable;
    GroupBox7: TGroupBox;
    GroupBox10: TGroupBox;
    MainMenu1: TMainMenu;
    menu_parametrs_system: TMenuItem;
    Menu_modeling: TMenuItem;
    Menu_algoritm: TMenuItem;
    Menu_krit_ostanovsa: TMenuItem;
    Menu_krit_optimization: TMenuItem;
    Menu_Control: TMenuItem;
    Menu_object: TMenuItem;
    N2: TMenuItem;
    N3: TMenuItem;
    N4: TMenuItem;
    kriteriy_graphiks: TPageControl;
    perehodni_proces: TTabSheet;
    Chart1: TChart;
    Series1: TLineSeries;
    Series2: TLineSeries;
    Series3: TLineSeries;
    Series4: TLineSeries;
    Series5: TLineSeries;
    Series6: TLineSeries;
    Series7: TLineSeries;
    Series8: TLineSeries;
    Series9: TLineSeries;
    Series10: TLineSeries;
    Series11: TLineSeries;
    Series12: TLineSeries;
    Series13: TLineSeries;
    Series14: TLineSeries;
    procedure FormActivate(Sender: TObject);//заполнение начальных данных
    procedure Start_PIPClick(Sender: TObject);
    procedure Graph_pereh(Sender: TObject;n_g:byte);
    procedure Button1Click(Sender: TObject);
    procedure FormPaint(Sender: TObject);
    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure Menu_ControlClick(Sender: TObject);
    procedure Menu_objectClick(Sender: TObject);
    procedure Menu_modelingClick(Sender: TObject);
    procedure Menu_model_sensitiveClick(Sender: TObject);
    procedure Menu_krit_ostanovsaClick(Sender: TObject);
    procedure Menu_krit_optimizationClick(Sender: TObject);
    procedure Button2Click(Sender: TObject);
    procedure Menu_extrapolyciyClick(Sender: TObject);
    procedure Menu_polu_integrirovanieClick(Sender: TObject);
    procedure N2Click(Sender: TObject);
    procedure N3Click(Sender: TObject);
    procedure N4Click(Sender: TObject);//2 - ?? ????? ???????

  private
    { Private declarations }
  public
    { Public declarations }
  end;

 const  count_elementov_matrix = 300;
                         N_count = 2;//количество инерц. звеньев для приближенного вычисления блока запаздывания


  
   type pid_rule = record
           b1:Extended;
           b2:Extended;
           b3:Extended;
           b4:Extended;
          end;
   type m_massive = array of Extended;


var
           main_form: Tmain_form;

       D:array[1..2,1..count_elementov_matrix] of Extended;

          XOB,XOB1, XOB2, XOB3,XOB4, XOB5, XOB6,XOB7,XOB_etalon:object_mod;
          XOB_du_kob,XOB_dGp_kob, XOB_du_tau_ob, XOB_dGp_tau_ob:object_mod;
          XOB_du_q_kob, XOB_ddu_q_kob, XOB_du_q_tau_ob,XOB_ddu_q_tau_ob : array  of object_mod;
                                                      XOB_m: array of array of object_mod;
  {секция 1 - переменные для моделирование САУ}

       deltaT:Extended;//параметр для приближенного вычисления блока запаздывания
          kob:Extended;//параметр звена
         Tob1:Extended;//параметр звена
         Tob2:Extended;//параметр звена
          tay:Extended;//время запаздывания
        lamda:Extended;//задающее воздействие - задаётся
      epsilon, dx_epsilon:Extended;//ошибка системы - вычисляется
     epsilon1:Extended;//ошибка системы - предыдущее значение
            u:Extended;//управляющий сигнал - вычисляется
      dx,x,x1,x2,pred_x, dksi2, pred_ksi2, max_x:Extended;//выходной сигнал - вычисляется
            L:Extended;//длина моделирования - задаётся
        noise,f_noise:extended;//разброс "шума"
           dt:Extended;//временной шаг - задаётся
        summa_didd_sqrdt:Extended;//сумма квадратов составляющих градиента

            t:Extended;//время движения системы задаётся - вычисляется
   i_shag_APO:word;//счётчик цикла - основной
            j:word;//счётчик цикла - для параметрического несоответствия
           i_step_min:extended;//счётчик шагов для критерия останова минимальное значение
           j_step_min:word;//счётчик блоков для критерия останова минимальное значение
           min_local_step_min:Extended;//текущее минимальное значение для критерия на основе минимального значения
           min_global_step_min:Extended;//глобальное минимальное значение для критерия на основе минимального значения

             n_flag:byte;// показатель переключения для пПИ-регулятора
   {секция 2 - переменные для вычисление производных по параметрам регулятора}
dGcdq1:Extended;//2 составной член для вычисления dudq1
 dGcdq2:Extended;//2 составной член для вычисления dudq2
 dGcdq3:Extended;//2 составной член для вычисления dudq3
 dGcdq4:Extended;//2 составной член для вычисления dudq4
 dGcdq5:Extended;//2 составной член для вычисления dudq5
 dudq5_chislo:Extended;
 dGcdq6:Extended;//2 составной член для вычисления dudq6
 dudq6_chislo:Extended;
 dudq7_chislo:Extended;
     {секция 3 - переменные для алгоритма поиска нижних и верхних пределов при параметрическом несоответствии}
         didq_o:m_massive;//составляющие градиента для объекта
         didq_m:m_massive;//составляющие градиента для модели объекта
      cos_alpha:extended;//для cos угла между векторами
           mM_m:extended;//для отношения между градиентами
          delta:extended;//прирашения параметров модели объекта управления
       start_pn:boolean;//показатель того, что алгоритм ПН запущен
        stop_pn:boolean;//показатель того, что алгоритм ПН нужно останавливать
   work_1_model:boolean;
 {переменные для алгоритма}
               y: array of extended; // массив штрафных функций
            dudq: array of extended; // массив производных от u по q
            ddu_q_kob, ddu_q_tau_ob: array of extended;
didq, djdq:array of Extended;//составляющие градиента
      didq_1:array of Extended;//хранить пред. знач. составляющих градиента [n-1]
      didq_2:array of Extended;//хранить пред. знач. составляющих градиента [n-2]
     delta_q:array of extended;//дельта параметров настройки для экстраполяции
   delta_q_1:array of extended;//дельта параметров настройки для экстраполяции[n-1]

 h_extra:array of Extended;//вектор-экстраполяции оценки качества

 de_ksi, de_ksi_pre, ksi,  ksi_q_kob,ksi_q_tau_ob :array of Extended;//значений функций чувуствительности
 compact_1,compact_2:extended;
 ksi_kob, ksi_tau_ob, dudkob, dudtau_ob:extended;
 ksi2:array of array of Extended;//значений функций чувствительности второго порядка
 ddIdq:array of array of Extended;//значения составл град второго порядка
 dduqq,y_m:array of array of Extended;//значения dduddq

 ksi_max:array of Extended;//значений функций чувуствительности для max_x
       q,q0,q1,q2:array of extended;//вектор-настройки
    dt_s:array of extended;//вектор для шага спуска
             kriteriy2, kriteriy1,kriteriy, krit_int2:Extended;//критерий оптимизации
              integral_kvadrat_kriteriy:Extended;//интегрально-квадратичный критерий
              pereregulirovanie_kriteriy:Extended;//перергулирование критерий
              vremy_regul_kriteriy:Extended;//время регулирование критерий
                    krit_massiv_file:file of Extended;//содержит минимальные значения критерие на опред. промежутке

                       stop_algoritm:boolean;//при true алгоритм останавливается
                        A:array[1..2,1..count_elementov_matrix] of Extended;
              B:array[1..2,1..count_elementov_matrix] of Extended;
              C:array[1..2,1..count_elementov_matrix] of Extended;
               nomer_graphika:byte;//номер графика
               counter:word;//подсчёт количества шагов при моделирование h(t)

    var
 {переменные для САУ котла}
   {по прямому кан.}par_Tob1_x,par_Tob2_x,par_kob_x,
   {по вспомог. кан.}par_Tob1_z,par_Tob2_z,par_kob_z,
   {пи регулятор}par_q1,par_q2,
   {параметры реально-дифференцирующего звена}
    par_kd{усиление},par_td{время}:Extended;//параметры сау котла


    {переменные для алгоритма флэтчера-ривса}
             d_m,d_m_pred:array of Extended;
             b0:Extended;

      sum_kv_didq,sum_kv_didq_pred:extended;

      {для критерия останова по количеству приращений}
            S_I, S_dIdq1,S_dIdq2,S_dIdq3,S_dIdq4, S_dIdq5, S_dIdq6:extended; // количество
            dIdq1_pred, dIdq2_pred, dIdq3_pred, dIdq4_pred, dIdq5_pred, dIdq6_pred: Extended;//предыдущее значение сост. градиента
            delta_I, delta_I_pred, I_pred: extended; //предыдущее критерия
                                 n1_z,n2_z:byte;
      //для реализации реле
               variant_rele:byte;
procedure model_sensitive_siso;//вычисление чувствительности
procedure upravlenie;//получение управляющего сигнала для модели SISO
procedure clear_graphiks(p_nomer:byte);//очистка графиков
procedure vivod_graphiks(p_nomer:byte);//вывод графиков
procedure save_graphiks;//сохранить графики в графическом файле
procedure inicial_data;//заполнение переменными начальными данными


procedure one_step_apo;//один шаг алгоритма



procedure raschet_q;//расчёт настроечных параметров


function  opredelenie_nomer_reg:byte;//определить какой выбран регулятор



function ostanoka_algoritma_siso:boolean;//возвращает истину если алгоритм пора останавливать

implementation

uses Unit_shurnal_work, Unit_polu_postoynnoe_integrirovanie, frm_gr_krit,
  q1_sensitive, frm_Graphik_q;



{$R *.dfm}



procedure Tmain_form.FormActivate(Sender: TObject);
begin
with frm_shurnal_work do
 begin
  StringGrid1.Cells[0,0]:='№';
  StringGrid1.Cells[1,0]:='q1';
  StringGrid1.Cells[2,0]:='q2';
  StringGrid1.Cells[3,0]:='q3';
  StringGrid1.Cells[4,0]:='q4';
  StringGrid1.Cells[5,0]:='q5';
  StringGrid1.Cells[6,0]:='q6';
  StringGrid1.Cells[7,0]:='q7';
  StringGrid1.Cells[8,0]:='I критерий';
 end;
end;


procedure Tmain_form.Start_PIPClick(Sender: TObject);



begin// запуск алгоритма настройки регуляторов
{********---------------------------------------------------------------}
 ///Graph_pereh(Sender,0);
 inicial_data;//заполнение переменными начальными данными
 open_dop_files;//открыть дополн. файлы
 nomer_graphika:=strtoint(edit1.Text)-1;
 clear_graphiks(nomer_graphika);//процедура очистки графиков

  while stop_algoritm<>true do
   begin
    Refresh;
    i_shag_APO:=i_shag_APO+1;
    one_step_apo;//один шаг алгоритма
     raschet_q;//расчёт настроечных параметров
    vivod_graphiks(nomer_graphika);//отрисовка шага алгоритма
    stop_algoritm:=ostanoka_algoritma_siso;//возвращает истину если алгоритм пора останавливать

   end;
   close_dop_files; //закрыть вспомогательные файлы


   frm_graph_krit.Show;
   Graphik_didq.Show;
   Graphik_q.Show;

 // Graph_pereh(Sender,strtoint(edit1.Text)-1);//переходный процесс с настроечными параметрами
end;


procedure Tmain_form.Graph_pereh(Sender: TObject;n_g:byte);
 var integral_summa:real;
begin
Chart1.SeriesList[n_g].Clear;
Chart1.SeriesList[6].clear;

 open_dop_files;


 kriteriy:=0;
 integral_summa:=0;

  with frm_parametrs_object_odnokontur do
   begin
    kob:=StrToFloat(Input_Kob.Text);
    Tob1:=StrToFloat(Input_Tob1.Text);
    Tob2:=StrToFloat(Input_Tob2.Text);
    tay:=StrToFloat(Input_tay.Text);
    end;
   with frm_parametrs_modeling_odnokontur do
    begin
     lamda:=StrToFloat(input_g.Text);
     dt:=StrToFloat(Input_dt.Text);
     L:=StrToFloat(Input_L.Text);
    end;
   q:=nil;
   SetLength(q,8);

 with  frm_parametrs_control_odnokontur  do
  begin
 q[1]:=strtofloat(input_q1.text);
 q[2]:=strtofloat(input_q2.text);
 q[3]:=strtofloat(input_q3.text);
 q[4]:=strtofloat(input_q4.text);
  end;
  ShowMessage(floattostr(q[1])+' '+floattostr(q[2])+' '+floattostr(q[3])+' '+floattostr(q[4])+' '+floattostr(q[5]));

 zero_varible;
 rachet_ns;//расчёт длин блоков запаздывания


 while t<=L do
 begin

 epsilon:=lamda-x;//расчёт ошибки системы.
 dx_epsilon:=(epsilon-epsilon1)/dt;

 epsilon1:=epsilon;
 //if frm_kriteriy_optimization_odnokontur.integral_krit_type.Checked=true then
     //интеральный квадратичный критерий

       kriteriy:=kriteriy+sqr(epsilon)*dt;



 // if u>1/1 then
 //          kriteriy:=kriteriy+(+u-1/1)*dt
 // else
 //       kriteriy:=kriteriy+(epsilon)*dt;
//************************************
  {раздел расчёта u}

 if PI_SPS_type=true then
  begin//ПИ-регулятор c переменными параметрами
      if epsilon*dx_epsilon>=0 then pi_model(UPI,dt,epsilon,q[1],q[2])
      else  pi_model(UPI,dt,epsilon,q[3],q[4]);
      u:=Upi.b3;
  end;


 if PI_type=true then
      begin
       pi_model(UPI,dt,epsilon,q[1],q[2]);
       u:=UPI.b3;
      end;


 object_model(XOB,u,dt,Tob1,Tob2,Kob,false);
 object_model_etalon(XOB_etalon,lamda,dt,100,1.25,1);

 x:=XOB.x;
 dx:=(x-pred_x)/dt;
 pred_x:=x;


      Chart1.SeriesList[n_g].AddXY(t,x);
    if frm_kriteriy_optimization_odnokontur.etalon_mod_type.checked=true then
      Chart1.SeriesList[6].AddXY(t,XOB_etalon.x);
     // chart_x_t.SeriesList[3].AddXY(t,lamda-(5*lamda/100));// -5%
     // chart_x_t.SeriesList[4].AddXY(t,lamda+(5*lamda/100));// +5%

  t:=t+dt;//изменение времени системы
 end;
 {*************** конец цикла моделирование САУ}
 ShowMessage(floattostr(kriteriy));
 close_dop_files;
end;


procedure Tmain_form.Button1Click(Sender: TObject);
begin //без настройки
  Graph_pereh(Sender,strtoint(edit1.Text)-1);
end;

procedure Tmain_form.FormPaint(Sender: TObject);
begin
 Refresh;
end;

procedure Tmain_form.FormClose(Sender: TObject; var Action: TCloseAction);
begin
Application.Terminate;
end;

procedure model_sensitive_siso;
var i: longint;
begin//расчёт функций чувствительности путём построения модели чувствительности
//******расчёт функции чувствительности по параметру q1****************
with main_form do
begin

 if PI_type=true then
  begin
      pi_model(UPI1,dt,-ksi[1],q[1],q[2]);
      pi_dudq1_raschet(UPI_dudq1,epsilon);
      dudq[1]:=UPI1.b3+UPI_dudq1.b3;

     with frm_parametrs_object_odnokontur do
      begin
       if aperiod_zveno_2_zapazd_type.Checked=true then
        object_model(XOB1, dudq[1],dt,Tob1,Tob2,Kob,false);
       end;
  end;


  if PI_SPS_type=true then
  begin // полупостоянный регулятор

         pi_model_sps(UPI1,-ksi[1],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
         pi_dudq1_sps(UPI_dudq1,epsilon,dx_epsilon,x,dx,q[5],q[6]);

             dudq[1]:=UPI1.b3+UPI_dudq1.b3;

     with frm_parametrs_object_odnokontur do
      begin
       if aperiod_zveno_2_zapazd_type.Checked=true then
        object_model(XOB1, dudq[1],dt,Tob1,Tob2,Kob,false);
      end;

  end;


 ksi[1]:=XOB1.x;//итоговое значение для функции чувствительности ksi1



 //******расчёт функции чувствительности по параметру q2****************

 if PI_type=true then
  begin
      pi_model(UPI2,dt,-ksi[2],q[1],q[2]);
      pi_dudq2_raschet(UPI_dudq2,dt,epsilon);
       dudq[2]:=UPI2.b3+UPI_dudq2.b3;

    with frm_parametrs_object_odnokontur do
     begin
      if aperiod_zveno_2_zapazd_type.Checked=true then
         object_model(XOB2,dudq[2],dt,Tob1,Tob2,Kob,false);
      end;
  end;


  if PI_SPS_type=true then
  begin  // ПИспс-регулятор
     pi_model_sps(UPI2,-ksi[2],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
     pi_dudq2_sps(UPI_dudq2,dt,epsilon,dx_epsilon,x,dx,q[5],q[6]);

      dudq[2]:=UPI2.b3+UPI_dudq2.b3;

     with frm_parametrs_object_odnokontur do
     begin
      if aperiod_zveno_2_zapazd_type.Checked=true then
         object_model(XOB2,dudq[2],dt,Tob1,Tob2,Kob,false);
     end;

  end;

 if frm_kriteriy_optimization_odnokontur.compact1.Checked=false then
   ksi[2]:=XOB2.x//итоговое значение для функции чувствительности ksi2
   else
   ksi[2]:=ksi[2]+dt*ksi[1];




//***************по q3 ************************

if PI_SPS_type=true then
  begin // полупостоянный регулятор

         pi_model_sps(UPI3,-ksi[3],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
         pi_dudq3_sps(UPI_dudq3,epsilon,dx_epsilon,x,dx,q[5],q[6]);


             dudq[3]:=UPI3.b3+UPI_dudq3.b3;

     with frm_parametrs_object_odnokontur do
      begin
       if aperiod_zveno_2_zapazd_type.Checked=true then
        object_model(XOB3,dudq[3],dt,Tob1,Tob2,Kob,false);
      end;

  end;

  ksi[3]:=XOB3.x;//итоговое значение для функции чувствительности ksi3

   //  по q4 чувстительность

   if PI_SPS_type=true then
  begin  // ПИспс-регулятор

     pi_model_sps(UPI4,-ksi[4],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
     pi_dudq4_sps(UPI_dudq4,dt,epsilon,dx_epsilon,x,dx,q[5],q[6]);


      dudq[4]:=UPI4.b3+UPI_dudq4.b3;


     with frm_parametrs_object_odnokontur do
     begin
      if aperiod_zveno_2_zapazd_type.Checked=true then
         object_model(XOB4,dudq[4],dt,Tob1,Tob2,Kob,false);
     end;

    if frm_kriteriy_optimization_odnokontur.compact1.Checked=false then
   ksi[4]:=XOB4.x//итоговое значение для функции чувствительности ksi4
   else
   ksi[4]:=ksi[4]+dt*ksi[3];

  end;
  de_ksi[1]:=(ksi[1]-de_ksi_pre[1])/dt;
  de_ksi[2]:=(ksi[2]-de_ksi_pre[2])/dt;
  de_ksi[3]:=(ksi[3]-de_ksi_pre[3])/dt;
  de_ksi[4]:=(ksi[4]-de_ksi_pre[4])/dt;

  de_ksi_pre[1]:=ksi[1];
  de_ksi_pre[2]:=ksi[2];
  de_ksi_pre[3]:=ksi[3];
  de_ksi_pre[4]:=ksi[4];


//if frm_kriteriy_optimization_odnokontur.shtraf_funct_type.checked=true then
    if u>1/1 then
    begin//условие для расчёта штрафной функции
       y[1]:=dudq[1];
       y[2]:=dudq[2];
       y[3]:=dudq[3];
       y[4]:=dudq[4];
     end
    else
    begin
      y[1]:=0;
      y[2]:=0;
       y[3]:=0;
       y[4]:=0;
    end;

//***********************вычисление ksi_kob ksi_tauob
//ksi_kob
  if PI_SPS_type=true then
  begin // полупостоянный регулятор
     pi_model_sps(UPI_kob,-ksi_kob,dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
     dudkob:=UPI_kob.b3; //dudkob

     object_model(XOB_du_kob,dudkob,dt,Tob1,Tob2,Kob,false);
     object_model(XOB_dGp_kob,u,dt,Tob1,Tob2,1,false);

     ksi_kob:=XOB_du_kob.x+XOB_dGp_kob.x;// ksi_kob=Gp*dudkob+dGpdkob*u

//ksi_tau_ob
     pi_model_sps(UPI_tau_ob,-ksi_tau_ob,dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
     dudtau_ob:=UPI_tau_ob.b3; //dudkob

     object_model(XOB_du_tau_ob,dudtau_ob,dt,Tob1,Tob2,Kob,false);
     object_model_dtau_b(XOB_dGp_tau_ob,u,dt,Tob1,Tob2,Kob,false);

     ksi_tau_ob:=XOB_du_tau_ob.x+XOB_dGp_tau_ob.x;// ksi_kob=Gp*dudkob+dGpdkob*u

//ksi_kob по q_i
     i:=0;
     for i:=1 to 4 do
       begin //перебор по q

         pi_model_sps(UPI_q_kob[i],-ksi_q_kob[i],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);

         if i=1 then
            pi_dudq1_sps(UPI_ddu_q_kob[i],epsilon,dx_epsilon,x,dx,q[5],q[6]);

         if i=2 then
            pi_dudq2_sps(UPI_ddu_q_kob[i],dt,epsilon,dx_epsilon,x,dx,q[5],q[6]);

         if i=3 then
            pi_dudq3_sps(UPI_ddu_q_kob[i],epsilon,dx_epsilon,x,dx,q[5],q[6]);

         if i=4 then
            pi_dudq4_sps(UPI_ddu_q_kob[i],dt,epsilon,dx_epsilon,x,dx,q[5],q[6]);

         ddu_q_kob[i]:=UPI_ddu_q_kob[i].b3+UPI_q_kob[i].b3;

        object_model(XOB_du_q_kob[i],dudq[i],dt,Tob1,Tob2,1,false);
        object_model(XOB_ddu_q_kob[i],ddu_q_kob[i],dt,Tob1,Tob2,1,false);

         ksi_q_kob[i]:=XOB_du_q_kob[i].x+XOB_ddu_q_kob[i].x;

       end;

//ksi_tau_ob по q_i
    i:=0;
     for i:=1 to 4 do
       begin //перебор по q

         pi_model_sps(UPI_q_tau_ob[i],-ksi_q_tau_ob[i],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);

         if i=1 then
            pi_dudq1_sps(UPI_ddu_q_tau_ob[i],epsilon,dx_epsilon,x,dx,q[5],q[6]);

         if i=2 then
            pi_dudq2_sps(UPI_ddu_q_tau_ob[i],dt,epsilon,dx_epsilon,x,dx,q[5],q[6]);

         if i=3 then
            pi_dudq3_sps(UPI_ddu_q_tau_ob[i],epsilon,dx_epsilon,x,dx,q[5],q[6]);

         if i=4 then
            pi_dudq4_sps(UPI_ddu_q_tau_ob[i],dt,epsilon,dx_epsilon,x,dx,q[5],q[6]);

         ddu_q_tau_ob[i]:=UPI_ddu_q_tau_ob[i].b3+UPI_q_tau_ob[i].b3;

        object_model(XOB_du_q_tau_ob[i],dudq[i],dt,Tob1,Tob2,1,false);
        object_model(XOB_ddu_q_tau_ob[i],ddu_q_tau_ob[i],dt,Tob1,Tob2,1,false);

         ksi_q_tau_ob[i]:=XOB_du_q_tau_ob[i].x+XOB_ddu_q_tau_ob[i].x;

       end;



 end;

  end;





//**********************вычисление ksi_kob_q1234 ksi_tayob_q1234


end;
//****************************************************

procedure upravlenie;
begin//расчёт управляющего воздействия с регулятора
with main_form do
begin
 if PI_SPS_type=true then
   begin//выбран ПИспс-регулятор
   pi_model_sps(UPI,epsilon,dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
   u:=Upi.b3;
   end;


 if PI_type=true then
  begin
      pi_model(UPI,dt,epsilon,q[1],q[2]);
      u:=Upi.b3;
  end;



end;
end;

procedure clear_graphiks(p_nomer:byte);
begin//очистка графиков
 with frm_graph_krit do
  begin
    Chart1.SeriesList[p_nomer].Clear;
    Chart2.SeriesList[p_nomer].Clear;
  end;

   with Graphik_didq do
  begin
    Chart1.SeriesList[p_nomer].Clear;
    Chart2.SeriesList[p_nomer].Clear;
    Chart3.SeriesList[p_nomer].Clear;
    Chart4.SeriesList[p_nomer].Clear;
    Chart5.SeriesList[p_nomer].Clear;
  end;

   with Graphik_q do
  begin
    Chart1.SeriesList[p_nomer].Clear;
    Chart2.SeriesList[p_nomer].Clear;
    Chart3.SeriesList[p_nomer].Clear;
    Chart4.SeriesList[p_nomer].Clear;
    Chart5.SeriesList[p_nomer].Clear;
        Chart6.SeriesList[p_nomer].Clear;
  end;


end;
procedure vivod_graphiks(p_nomer:byte);
begin
 with main_form do
  begin
 //отрисовка составляющих градиента целевой функции
  { Chart_didq1.SeriesList[p_nomer].AddXY(i_shag_APO,didq[1]);
   Chart_didq2.SeriesList[p_nomer].AddXY(i_shag_APO,didq[2]);
   Chart_didq3.SeriesList[p_nomer].AddXY(i_shag_APO,didq[3]);
   Chart_didq4.SeriesList[p_nomer].AddXY(i_shag_APO,didq[4]);
   Chart_didq5.SeriesList[p_nomer].AddXY(i_shag_APO,didq[5]);
   Chart_didq6.SeriesList[p_nomer].AddXY(i_shag_APO,didq[6]);
   Chart_didq7.SeriesList[p_nomer].AddXY(i_shag_APO,didq[7]);

   //отрисовка параметров регулятора
   Chart_q1.SeriesList[p_nomer].AddXY(i_shag_APO,q[1]);
   Chart_q2.SeriesList[p_nomer].AddXY(i_shag_APO,q[2]);
   Chart_q3.SeriesList[p_nomer].AddXY(i_shag_APO,q[3]);
   Chart_q4.SeriesList[p_nomer].AddXY(i_shag_APO,q[4]);
   Chart_q5.SeriesList[p_nomer].AddXY(i_shag_APO,q[5]);
   Chart_q6.SeriesList[p_nomer].AddXY(i_shag_APO,q[6]);
   Chart_q7.SeriesList[p_nomer].AddXY(i_shag_APO,q[7]);

   //отрисовка критериев
   Chart_Integral_kriteriy.SeriesList[p_nomer].AddXY(i_shag_APO,integral_kvadrat_kriteriy);
   Chart_perereg_kriteriy.SeriesList[p_nomer].AddXY(i_shag_APO,pereregulirovanie_kriteriy);
   Chart_vremy_reg_kriteriy.SeriesList[p_nomer].AddXY(i_shag_APO,vremy_regul_kriteriy);
            }
   end;
end;
procedure save_graphiks;
begin//сохранить результирующие графики
with main_form do
 begin
  { Chart_didq1.SaveToBitmapFile('picture\gr\didq1.bmp');
   Chart_didq2.SaveToBitmapFile('picture\gr\didq2.bmp');
   Chart_didq3.SaveToBitmapFile('picture\gr\didq3.bmp');
   Chart_didq4.SaveToBitmapFile('picture\gr\didq4.bmp');
   Chart_didq5.SaveToBitmapFile('picture\gr\didq5.bmp');
   Chart_didq6.SaveToBitmapFile('picture\gr\didq6.bmp');
   Chart_didq7.SaveToBitmapFile('picture\gr\didq7.bmp');

   Chart_didq1.SaveToBitmapFile('picture\gr\didq1.bmp');
   Chart_didq2.SaveToBitmapFile('picture\gr\didq2.bmp');
   Chart_didq3.SaveToBitmapFile('picture\gr\didq3.bmp');
   Chart_didq4.SaveToBitmapFile('picture\gr\didq4.bmp');
   Chart_didq5.SaveToBitmapFile('picture\gr\didq5.bmp');
   Chart_didq6.SaveToBitmapFile('picture\gr\didq6.bmp');
   Chart_didq7.SaveToBitmapFile('picture\gr\didq7.bmp');    }

     //отрисовка критериев
  { Chart_Integral_kriteriy.SaveToBitmapFile('picture\gr\integral.bmp');
   Chart_perereg_kriteriy.SaveToBitmapFile('picture\gr\pereregulirovanie.bmp');
   Chart_vremy_reg_kriteriy.SaveToBitmapFile('picture\gr\vremy_regulirovanie.bmp');
  }
 end;
end;

function  opredelenie_nomer_reg:byte;
begin//определение номера регулятора
with main_form do
 begin
  if PI_type=true then Result:=2;
    if PID_type=true then Result:=3;
      if PIR1_type=true then Result:=4;
        if PIR2_type=true then Result:=4;
  if PI_SPS_type=true then Result:=4;
 end;
end;

procedure inicial_data;//заполнение переменными начальными данными
begin
with main_form do
 begin

        {для критерия останова по количеству приращений}
            S_I:=0;
            S_dIdq1:=0;
            S_dIdq2:=0;
            S_dIdq3:=0;
            S_dIdq4:=0;
            S_dIdq5:=0;
            S_dIdq6:=0;
            dIdq1_pred:=0;
            dIdq2_pred:=0;
            dIdq3_pred:=0;
            dIdq4_pred:=0;
            dIdq5_pred:=0;
            dIdq6_pred:=0;
            delta_I:=0;
            delta_I_pred:=0;
            I_pred:=0;



   q:=nil;
   SetLength(q,8);

  


   with frm_parametrs_control_odnokontur do
   begin
    q[1]:=StrToFloat(Input_q1.Text);
    q[2]:=StrToFloat(Input_q2.Text);
    q[3]:=StrToFloat(Input_q3.Text);
    q[4]:=StrToFloat(Input_q4.Text);


    {шаги спуска по настраиваемым параметрам}
   dt_s:=nil;
   SetLength(dt_s,8);
   dt_s[1]:=strtofloat(frm_kriteriy_optimization_odnokontur.dst1.text);      //0.1
   dt_s[2]:=strtofloat(frm_kriteriy_optimization_odnokontur.dst2.text);  //0.001
   dt_s[3]:=strtofloat(frm_kriteriy_optimization_odnokontur.dst3.text);
   dt_s[4]:=strtofloat(frm_kriteriy_optimization_odnokontur.dst4.text);
   dt_s[5]:=0;
   dt_s[6]:=0;
end;

   
  


   {выбранный регулятор}
   nomer_regulutor:=opredelenie_nomer_reg;

   {номер графика}
   nomer_graphika:=strtoint(edit1.text)-1;

   {для алгоритма настройки}
   kriteriy2:=10000;
   kriteriy1:=10000;//предыдущее значение критерия для первого шага алгоритма
   kriteriy:=0;//значения критерия
   min_local_step_min:=1000000;//минимальное значение критерия yf
   i_step_min:=0;//подсчёт длины блока
   j_step_min:=0;//подсчёт блоков
   i_shag_APO:=0;
   stop_algoritm:=false;

   {обнуление для вектора экстраполяции}
   didq_1:=nil;
   SetLength(didq_1,8);

   didq_2:=nil;
   SetLength(didq_2,8);

   delta_q:=nil;
   SetLength(delta_q,8);

   delta_q_1:=nil;
   SetLength(delta_q_1,8);


   d_m:=nil;
   SetLength(d_m,8);



   d_m_pred:=nil;
   SetLength(d_m_pred,8);

   d_m_pred[1]:=1000000;
   d_m_pred[2]:=1000000;
   d_m_pred[3]:=1000000;
   d_m_pred[4]:=1000000;
   d_m_pred[5]:=1000000;
   d_m_pred[6]:=1000000;
   b0:=0;

   sum_kv_didq:=0;
   sum_kv_didq_pred:=0;

 end;
end;

procedure one_step_apo;//один шаг алгоритма
 var
       i_cicl:byte;//вспомогательно для цикла
       j_cicl:byte;//вспомогательно для цикла


begin
with main_form do
begin

 randomize; // обнуление генератора
 zero_varible; //обнуление переменных
 rachet_ns;//расчёт длин блоков запаздывания
 counter:=0;


  Chart1.SeriesList[nomer_graphika].clear;
 main_form.Caption:='';


while t<=L do// интервал интегрирования
 begin
    counter:=counter+1;


   epsilon:=lamda-x;//расчёт ошибки системы.
   dx_epsilon:=(epsilon-epsilon1)/dt; //производная ошибки
   epsilon1:=epsilon;// предыдущее значение ошибки

   if epsilon*dx_epsilon>=0 then//переключение для функций чувствительности
   begin
     n1_z:=1;
   end
     else
       begin
    n1_z:=0;
       end;


//************************************
{раздел расчёта u}

 if PI_type=true then
  begin//классический ПИ-регулятор
      pi_model(UPI,dt,epsilon,q[1],q[2]);
      u:=Upi.b3;
  end;


  if PI_SPS_type=true then
  begin//ПИ-регулятор c переменными параметрами
    pi_model_sps(UPI,epsilon,dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
    u:=Upi.b3;
  end;

  {раздел расчёта x}

  {расчёт критерия оптимизации} {1}
  krit_int2:=krit_int2+epsilon*epsilon*dt;
  if frm_kriteriy_optimization_odnokontur.integral_krit_type.Checked=true then
     //интеральный квадратичный критерий
     begin
     if u>1 then
             kriteriy:=kriteriy+2*(u-1)*dt ;
                 //  else kriteriy:=kriteriy+epsilon*epsilon*dt;

     end;
    //if epsilon>=0 then
    //  kriteriy:=kriteriy+sqr(epsilon)*dt
   //    else
   //      kriteriy:=kriteriy+ strtofloat(frm_kriteriy_optimization_odnokontur.b.text)*sqr(epsilon)*dt;

  if frm_kriteriy_optimization_odnokontur.grub_krit_type.Checked=true then
     //kriteriy:=kriteriy+dx_epsilon*dx_epsilon*dt;
      kriteriy:=kriteriy+4*epsilon*epsilon*(ksi_kob*ksi_kob{+ksi_tau_ob*ksi_tau_ob})*dt;
     //  kriteriy:=kriteriy+(-2)*epsilon*(ksi_kob+ksi_tau_ob)*dt;
     //   kriteriy:=kriteriy+epsilon*epsilon*(ksi_kob*ksi_kob+ksi_tau_ob*ksi_tau_ob)*dt;

  if frm_kriteriy_optimization_odnokontur.module_krit_type.Checked=true then
     //модульный критерий {2}
      kriteriy:=kriteriy+abs(epsilon)*dt;

  if frm_kriteriy_optimization_odnokontur.module_krit_type.Checked=true then
     //линеный критерий критерий {3]
      kriteriy:=kriteriy+epsilon*dt;

  if frm_kriteriy_optimization_odnokontur.etalon_mod_type.checked=true then
      begin //эталонная модель критерий {4}
       object_model_etalon(XOB_etalon,lamda,dt,100,1.25,1);
       kriteriy:=kriteriy+sqr(-XOB.x+XOB_etalon.x)*dt;
      end;

  if frm_kriteriy_optimization_odnokontur.shtraf_funct_type.checked=true then
    begin
    if u>1 then
        kriteriy:=kriteriy+(u-1/1)*dt
       else
        kriteriy:=kriteriy;

    end;


   model_sensitive_siso;//расчёт чувствительности

   // ограничения на выход регулятора
 // if u>1/1 then u:=0.98;

 with frm_parametrs_object_odnokontur do
 begin
  if aperiod_zveno_2_zapazd_type.Checked=true then//выбрали апериод. звено 2-го порядка с запаздыванием
     object_model(XOB,u,dt,Tob1,Tob2,Kob,false);
 end;
 x:=XOB.x;
 dx:=(x-pred_x)/dt;
 pred_x:=x;



  {ограничения на составляющие градиента целевой функции}

   {расчёт составляющих градиента}
   i_cicl:=0;

      //for i_cicl:=1 to nomer_regulutor do
        // if frm_kriteriy_optimization_odnokontur.etalon_mod_type.checked=true then
        //     didq[i_cicl]:=didq[i_cicl]+(-2*(-XOB.x+XOB_etalon.x)*ksi[i_cicl]*dt)
        //              else
         //               begin

       if PI_type=true then
        begin
         didq[1]:=didq[1]+(-2*ksi[1]*epsilon+y[1])*dt;
         didq[2]:=didq[2]+(-2*ksi[2]*epsilon+y[2])*dt;

       end;

      i_cicl:=0;
      if PI_SPS_type=true then
        begin


       if frm_kriteriy_optimization_odnokontur.integral_krit_type.Checked=true then
          for i_cicl:= 1 to nomer_regulutor do // интегральный критерий
                didq[i_cicl]:=didq[i_cicl]+{(-2*epsilon*ksi[i_cicl]+}2*y[i_cicl]*dt;

        if frm_kriteriy_optimization_odnokontur.grub_krit_type.Checked=true then
          for i_cicl:= 1 to nomer_regulutor do
           // didq[i_cicl]:=didq[i_cicl]+ (-2)*dx_epsilon*ksi[i_cicl]*dt;
          didq[i_cicl]:=didq[i_cicl]+4*(-2*epsilon*ksi[i_cicl]*(ksi_kob*ksi_kob{+ksi_tau_ob*ksi_tau_ob})
                           +epsilon*epsilon*(2*ksi_kob*ksi_q_kob[i_cicl]{+2*ksi_tau_ob*ksi_q_tau_ob[i_cicl]}))*dt;

                          //didq[i_cicl]:=didq[i_cicl]+(-2)*(-ksi[i_cicl]*(ksi_kob+ksi_tau_ob)+epsilon*(ksi_q_kob[i_cicl]+ksi_q_tau_ob[i_cicl]))*dt;
//didq[i_cicl]:=didq[i_cicl]+(-2*ksi[i_cicl]*epsilon*(ksi_kob+ksi_tau_ob)+epsilon*epsilon*
//(2*ksi_kob*ksi_q_kob[i_cicl]+2*ksi_tau_ob*ksi_q_tau_ob[i_cicl]))*dt;


         // for i_cicl:= 1 to 4 do // модульный критерий
        //   didq[i_cicl]:=didq[1]+(-ksi[i_cicl])*2*epsilon*dt;

        //  for i_cicl:= 1 to 4 do // линейный критерий
        //   didq[i_cicl]:=didq[1]+(-ksi[i_cicl])*dt;

       //   for i_cicl:= 1 to 4 do // добавляем штрафную функцию
       //      didq[i_cicl]:=didq[i_cicl]+y1[i_cicl]*dt;


        end;

  //  расчёт чувствительности второго порядка

  //расчёт выхода с регулятора
      pi_model_sps(UPI_kis2[1,1],-ksi2[1,1],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[2,1],-ksi2[2,1],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[3,1],-ksi2[3,1],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[4,1],-ksi2[4,1],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);

      pi_model_sps(UPI_kis2[1,2],-ksi2[1,2],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[2,2],-ksi2[2,2],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[3,2],-ksi2[3,2],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[4,2],-ksi2[4,2],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);

      pi_model_sps(UPI_kis2[1,3],-ksi2[1,3],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[2,3],-ksi2[2,3],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[3,3],-ksi2[3,3],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[4,3],-ksi2[4,3],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);

      pi_model_sps(UPI_kis2[1,4],-ksi2[1,4],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[2,4],-ksi2[2,4],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[3,4],-ksi2[3,4],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);
      pi_model_sps(UPI_kis2[4,4],-ksi2[4,4],dt,epsilon,dx_epsilon,x,dx,q[1],q[2],q[3],q[4],q[5],q[6]);

    //q1
     dduqq[1,1]:= -n1_z*ksi[1]+UPI_kis2[1,1].b3-ksi[1]*n1_z;

     UPI_kis2[2,1].p1:=UPI_kis2[2,1].p1+(-1)*dt*n1_z*ksi[1];
     dduqq[2,1]:=  UPI_kis2[2,1].p1+UPI_kis2[2,1].b3-ksi[2]*n1_z;

     dduqq[3,1]:= -n2_z*ksi[1]+UPI_kis2[3,1].b3-ksi[3]*n1_z;

     UPI_kis2[4,1].p1:=UPI_kis2[4,1].p1+(-1)*dt*n2_z*ksi[1];
     dduqq[4,1]:= UPI_kis2[4,1].p1+UPI_kis2[4,1].b3-ksi[4]*n1_z;

    //q2
     UPI_kis2[1,2].p1:=UPI_kis2[1,2].p1+(-1)*dt*n1_z*ksi[1];
     dduqq[1,2]:= -n1_z*ksi[2]+UPI_kis2[1,2].b3+UPI_kis2[1,2].p1;

     UPI_kis2[2,2].p1:=UPI_kis2[2,2].p1+(-1)*dt*n1_z*ksi[2];
     UPI_kis2[2,2].p2:=UPI_kis2[2,2].p2+(-1)*dt*n1_z*ksi[2];
     dduqq[2,2]:= UPI_kis2[2,2].p1+UPI_kis2[2,2].b3+UPI_kis2[2,2].p2;

     UPI_kis2[3,2].p1:=UPI_kis2[3,2].p1+(-1)*dt*n1_z*ksi[3];
     dduqq[3,2]:= -n2_z*ksi[2]+UPI_kis2[3,2].b3+UPI_kis2[3,2].p1;

     UPI_kis2[4,2].p1:=UPI_kis2[4,2].p1+(-1)*dt*n2_z*ksi[2];
     UPI_kis2[4,2].p2:=UPI_kis2[4,2].p2+(-1)*dt*n1_z*ksi[4];
     dduqq[4,2]:= UPI_kis2[4,2].p1+UPI_kis2[4,2].b3+UPI_kis2[4,2].p2;

    //q3
     dduqq[1,3]:= -n1_z*ksi[3]+UPI_kis2[1,3].b3-ksi[1]*n2_z;

     UPI_kis2[2,3].p1:=UPI_kis2[2,3].p1+(-1)*dt*n1_z*ksi[3];
     dduqq[2,3]:= UPI_kis2[2,3].p1+UPI_kis2[2,3].b3-ksi[2]*n2_z;

     dduqq[3,3]:= -n2_z*ksi[3]+UPI_kis2[3,3].b3-ksi[3]*n2_z;

     UPI_kis2[4,3].p1:=UPI_kis2[4,3].p1+(-1)*dt*n2_z*ksi[3];
     dduqq[4,3]:= UPI_kis2[4,3].p1+UPI_kis2[4,3].b3-ksi[4]*n2_z;

    //q4
    UPI_kis2[1,4].p1:=UPI_kis2[1,4].p1+(-1)*dt*n2_z*ksi[1];
     dduqq[1,4]:= -n1_z*ksi[4]+UPI_kis2[1,4].b3+UPI_kis2[1,4].p1;

     UPI_kis2[2,4].p1:=UPI_kis2[2,4].p1+(-1)*dt*n1_z*ksi[4];
     UPI_kis2[2,4].p2:=UPI_kis2[2,4].p2+(-1)*dt*n2_z*ksi[2];

     dduqq[2,4]:= UPI_kis2[2,4].p1+UPI_kis2[2,4].b3+UPI_kis2[2,4].p2;

     UPI_kis2[3,4].p1:=UPI_kis2[3,4].p1+(-1)*dt*n2_z*ksi[3];
     dduqq[3,4]:= -n2_z*ksi[4]+UPI_kis2[3,4].b3+UPI_kis2[3,4].p1;

     UPI_kis2[4,4].p1:=UPI_kis2[4,4].p1+(-1)*dt*n2_z*ksi[4];
     UPI_kis2[4,4].p2:=UPI_kis2[4,4].p2+(-1)*dt*n2_z*ksi[4];
     dduqq[4,4]:= UPI_kis2[4,4].p1+UPI_kis2[4,4].b3+UPI_kis2[4,4].p2;


     if u>1 then
    begin
      for i_cicl:= 1 to nomer_regulutor do
       for j_cicl:= 1 to nomer_regulutor do
         y_m[i_cicl,j_cicl]:=dduqq[4,4];
    end
    else
    begin
       for i_cicl:= 1 to nomer_regulutor do
       for j_cicl:= 1 to nomer_regulutor do
         y_m[i_cicl,j_cicl]:=0;

    end;

     i_cicl:=0;
     j_cicl:=0;
      for i_cicl:= 1 to nomer_regulutor do
       for j_cicl:= 1 to nomer_regulutor do
          begin
           object_model(XOB_m[i_cicl,j_cicl],dduqq[i_cicl,j_cicl],dt,Tob1,Tob2,Kob,false);
           ksi2[i_cicl,j_cicl]:=XOB_m[i_cicl,j_cicl].x;
          end;

    i_cicl:=0;
    j_cicl:=0;

    for i_cicl:= 1 to nomer_regulutor do
     for j_cicl:= 1 to nomer_regulutor do
       begin
     //   ddIdq[i_cicl,j_cicl]:=ddIdq[i_cicl,j_cicl]+dt*(2*(-ksi2[i_cicl,j_cicl]*epsilon+ksi[i_cicl]*ksi[j_cicl]));
              ddIdq[i_cicl,j_cicl]:=ddIdq[i_cicl,j_cicl]+dt*(-ksi2[i_cicl,j_cicl]+y_m[i_cicl,j_cicl]);
       end;

    //расчёт составляющих градиент грубого критерия


   t:=t+dt;//изменение времени системы

end;{*************** конец цикла моделирование САУ}
  
   delta_I:=kriteriy-I_pred;


  with frm_graph_krit do
  begin  //отрисовка интегрального критерия
    Chart1.SeriesList[nomer_graphika].AddXY(i_shag_APO, kriteriy);
    end;

   with Graphik_didq do
  begin
    Chart1.SeriesList[nomer_graphika].AddXY(i_shag_APO, didq[1]);
    Chart2.SeriesList[nomer_graphika].AddXY(i_shag_APO, didq[2]);
    Chart3.SeriesList[nomer_graphika].AddXY(i_shag_APO, didq[3]);
    Chart4.SeriesList[nomer_graphika].AddXY(i_shag_APO, didq[4]);
    Chart5.SeriesList[nomer_graphika].AddXY(i_shag_APO, didq[5]);
    Chart6.SeriesList[nomer_graphika].AddXY(i_shag_APO, didq[6]);
  end;

   with Graphik_q do
  begin
    Chart1.SeriesList[nomer_graphika].AddXY(i_shag_APO, q[1]);
    Chart2.SeriesList[nomer_graphika].AddXY(i_shag_APO, q[2]);
    Chart3.SeriesList[nomer_graphika].AddXY(i_shag_APO, q[3]);
    Chart4.SeriesList[nomer_graphika].AddXY(i_shag_APO, q[4]);
    Chart5.SeriesList[nomer_graphika].AddXY(i_shag_APO, q[5]);
    Chart6.SeriesList[nomer_graphika].AddXY(i_shag_APO, q[6]);
   end;




   //ограничения целевой функции
 //  if kriteriy>1000000 then kriteriy:=1000000;
   //ввод данных в таблицу журнал
   i_cicl:=0;
   frm_shurnal_work.StringGrid1.Cells[0,i_shag_APO]:=inttostr(i_shag_APO);
   frm_shurnal_work.StringGrid2.Cells[0,i_shag_APO]:=inttostr(i_shag_APO);

   for i_cicl:=1 to nomer_regulutor do
     begin
      frm_shurnal_work.StringGrid2.Cells[i_cicl,i_shag_APO]:=floattostr(didq[i_cicl]);
      frm_shurnal_work.StringGrid1.Cells[i_cicl,i_shag_APO]:=floattostr(q[i_cicl]);

     end;

    //вывод информацию в таблицу при привышении знач. целевой функции
    if kriteriy=1000000  then
      frm_shurnal_work.StringGrid1.Cells[8,i_shag_APO]:='Превышен предел'
            else
      frm_shurnal_work.StringGrid1.Cells[8,i_shag_APO]:=floattostr(kriteriy);
     //хранение параметров мин. критерий
   if  min_local_step_min>kriteriy then
                         begin
                           min_local_step_min:=kriteriy;

                           //ввод данных в поля ввода
                        with frm_parametrs_control_odnokontur do
                         begin
                          input_q1.Text:=floattostr(q[1]);
                          input_q2.Text:=floattostr(q[2]);
                          input_q3.Text:=floattostr(q[3]);
                          input_q4.Text:=floattostr(q[4]);
                
                         end;
                   end;
  end;

  end;


  
procedure raschet_q;//расчёт настроечных параметров
var            i_cicl:byte;
     summa_didd_sqrdt, s1_flet:extended;
f_05, f_2, f_1:boolean;//выбранные условия для коэффициентов усиления
                       //при экстраполяции оценки качества
begin

 {предварительный расчёт суммы квадратов составляющих градиента целевой функции}
       i_cicl:=0;
       summa_didd_sqrdt:=0;
       for i_cicl:=1 to nomer_regulutor do
           begin
            summa_didd_sqrdt:=summa_didd_sqrdt+sqr(didq[i_cicl]);
           end;



       if kriteriy<kriteriy1 then
        begin
         //увеличиваем шаг
          i_cicl:=0;
          for i_cicl:=1 to nomer_regulutor do
           dt_s[i_cicl]:=dt_s[i_cicl]*1.5;
        end
          else
          begin
          //уменьшаем шаг
           i_cicl:=0;
           for i_cicl:=1 to nomer_regulutor do
            dt_s[i_cicl]:=dt_s[i_cicl]*0.5;
          end;
     {end
      else
        begin

             if abs(didq[1])<abs(didq_1[1]) then  dt_s[1]:=dt_s[1]*1.5
               else dt_s[1]:=dt_s[1]*0.5;

            if abs(didq[2])<abs(didq_1[2]) then  dt_s[2]:=dt_s[2]*1.5
              else dt_s[2]:=dt_s[2]*0.5;

            if abs(didq[3])<abs(didq_1[3]) then  dt_s[3]:=dt_s[3]*1.5
              else dt_s[3]:=dt_s[3]*0.5;

            if abs(didq[4])<abs(didq_1[4]) then  dt_s[4]:=dt_s[4]*1.5
              else dt_s[4]:=dt_s[4]*0.5;
        end;
          }


       i_cicl:=0;
        for i_cicl:=1 to nomer_regulutor do
        // q[i_cicl]:=q[i_cicl]+dt_s[i_cicl]*d_m[i_cicl];

             if (summa_didd_sqrdt<>0) then
                   q[i_cicl]:=q[i_cicl]-dt_s[i_cicl]*didq[i_cicl]/sqrt(summa_didd_sqrdt)
              else
                  q[i_cicl]:=q[i_cicl];



   {****************расчёт предыдущих значений составляющих градиента*************}

          if i_shag_APO=1 then//для первого шага алгоритма
                          begin
                            i_cicl:=0;
                            for i_cicl:=1 to nomer_regulutor do
                             begin
                              didq_1[i_cicl]:=didq[i_cicl];
                              didq_2[i_cicl]:=0;
                              delta_q_1[i_cicl]:=delta_q[i_cicl];
                             end;
                          end;
          if i_shag_APO>1 then//для второго шага алгоритма
                          begin
                            i_cicl:=0;
                            for i_cicl:=1 to nomer_regulutor do
                             begin
                              didq_2[i_cicl]:=didq_1[i_cicl];
                              didq_1[i_cicl]:=didq[i_cicl];
                              delta_q_1[i_cicl]:=delta_q[i_cicl];
                             end;
                          end;

   kriteriy1:=kriteriy;{запомнили предыдущее значение критерия}
end;


function ostanoka_algoritma_siso:boolean;//возвращает истину если алгоритм пора останавливать
 var flag:byte;// показат. того что сост. гр. мен. 1
    i_cicl:byte;
 begin


 with main_form do
  begin
   if (i_shag_APO=25)or (krit_int2>130) then  result:=true;
   if frm_kriteriy_ostanova_odnokontur.kol_delta.Checked=true then
                                    begin
                  if (delta_I*delta_I_pred<0) then S_I:=S_I+1;
                  if (dIdq1_pred*didq[1]<0) then S_dIdq1:=S_dIdq1+1;
                   if (dIdq2_pred*didq[2]<0) then S_dIdq2:=S_dIdq2+1;
                  if (dIdq3_pred*didq[3]<0) then S_dIdq3:=S_dIdq3+1;
                   if (dIdq4_pred*didq[4]<0) then S_dIdq4:=S_dIdq4+1;


           //   if ((s_I>=50)or((S_dIdq1>=50)and(S_dIdq2>=50)and(S_dIdq3>=50)and(S_dIdq4>=50))) then  result:=true;

                  {предыдущее значение}

                  dIdq1_pred:=didq[1];
                  dIdq2_pred:=didq[2];
                  dIdq3_pred:=didq[3];
                  dIdq4_pred:=didq[4];
                  dIdq5_pred:=didq[5];
                  dIdq6_pred:=didq[5];
                  delta_I_pred:=delta_I;
                  I_pred:=kriteriy;
                                     end;

  { if kriteriy<min_local_step_min then
     begin
      min_local_step_min:=kriteriy;
     end;

   if i_shag_APO=10 then
        i_step_min:=min_local_step_min;

   if (i_shag_APO mod 10 = 0) and (i_shag_APO<>10)  then
      if i_step_min<min_local_step_min then i_step_min:=min_local_step_min
        else result:=true;
                           }



 end;


end;




procedure Tmain_form.Menu_ControlClick(Sender: TObject);
begin
 frm_parametrs_control_odnokontur.ShowModal;
end;

procedure Tmain_form.Menu_objectClick(Sender: TObject);
begin
 frm_parametrs_object_odnokontur.ShowModal;
end;

procedure Tmain_form.Menu_modelingClick(Sender: TObject);
begin
 frm_parametrs_modeling_odnokontur.ShowModal;
end;

procedure Tmain_form.Menu_model_sensitiveClick(Sender: TObject);
begin
    frm_parametrs_sensitive_odnokontur.ShowModal;
end;

procedure Tmain_form.Menu_krit_ostanovsaClick(Sender: TObject);
begin
frm_kriteriy_ostanova_odnokontur.Show;
end;

procedure Tmain_form.Menu_krit_optimizationClick(Sender: TObject);
begin
frm_kriteriy_optimization_odnokontur.Show;
end;

procedure Tmain_form.Button2Click(Sender: TObject);
begin
     frm_shurnal_work.Show;
end;

procedure Tmain_form.Menu_extrapolyciyClick(Sender: TObject);
begin
   frm_vektor_extrapolyciy.Show;
end;

procedure Tmain_form.Menu_polu_integrirovanieClick(Sender: TObject);
begin
frm_polupostoynnoe_integririovanie.show;
end;

procedure Tmain_form.N2Click(Sender: TObject);
begin// запуск алгоритма настройки регуляторов
{********---------------------------------------------------------------}
 ///Graph_pereh(Sender,0);
 inicial_data;//заполнение переменными начальными данными
 open_dop_files;//открыть дополн. файлы
 nomer_graphika:=strtoint(edit1.Text)-1;
 clear_graphiks(nomer_graphika);//процедура очистки графиков
 krit_int2:=0;

  while stop_algoritm<>true do
   begin
    Refresh;
    i_shag_APO:=i_shag_APO+1;
    one_step_apo;//один шаг алгоритма
     raschet_q;//расчёт настроечных параметров
    vivod_graphiks(nomer_graphika);//отрисовка шага алгоритма
    stop_algoritm:=ostanoka_algoritma_siso;//возвращает истину если алгоритм пора останавливать

   end;
   close_dop_files; //закрыть вспомогательные файлы


   frm_graph_krit.Show;
   Graphik_didq.Show;
   Graphik_q.Show;

 // Graph_pereh(Sender,strtoint(edit1.Text)-1);//переходный процесс с настроечными параметрами
end;

procedure Tmain_form.N3Click(Sender: TObject);
begin //без настройки
  Graph_pereh(Sender,strtoint(edit1.Text)-1);
end;

procedure Tmain_form.N4Click(Sender: TObject);
begin
     frm_shurnal_work.Show;
end;

end.
