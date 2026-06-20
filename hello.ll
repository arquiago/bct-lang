; ModuleID = 'BCT'
declare void @print(i8*)
declare i8* @readLine(i8*)
declare i8* @concat(i8*, i8*)

@str2 = private unnamed_addr constant [8 x i8] c"Hello, \00"
@str0 = private unnamed_addr constant [66 x i8] c"Merry Christmas! Welcome to the Brasilia Compiler of Types (BCT).\00"
@str1 = private unnamed_addr constant [19 x i8] c"What is your name?\00"

define i32 @main() {
  %tmp0 = getelementptr inbounds [66 x i8], [66 x i8]* @str0, i64 0, i64 0
  call void @print(i8* %tmp0)
  %tmp1 = getelementptr inbounds [19 x i8], [19 x i8]* @str1, i64 0, i64 0
  call void @print(i8* %tmp1)
  %tmp2 = call i8* @readLine(i8* null)
  %tmp3 = getelementptr inbounds [8 x i8], [8 x i8]* @str2, i64 0, i64 0
  %tmp4 = call i8* @concat(i8* %tmp3, i8* %tmp2)
  call void @print(i8* %tmp4)

  ret i32 0
}
