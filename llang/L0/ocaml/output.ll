; ModuleID = 'llang.c'
source_filename = "llang.c"
target datalayout = "e-m:o-i64:64-i128:128-n32:64-S128-Fn32"
target triple = "arm64-apple-macosx26.0.0"

@.str = private unnamed_addr constant [4 x i8] c"%d\0A\00", align 1

; Function Attrs: noinline nounwind optnone ssp uwtable(sync)
define ptr @1(i1 %0, ptr %1) #0 {
label_2:
  %3 = getelementptr i32, ptr null, i32 1
  %4 = ptrtoint ptr %3 to i64
  %5 = call ptr @malloc(i64 %4)
  store i32 0, ptr %5
  %15 = call ptr @malloc(i64 16) 
  %16 = getelementptr { ptr, ptr }, ptr %15, i32 0, i32 0
  store ptr @6, ptr %16
  %17 = getelementptr { i1, ptr }, ptr null, i32 1
  %18 = ptrtoint ptr %17 to i64
  %19 = call ptr @malloc(i64 %18)
  %20 = getelementptr { ptr, ptr }, ptr %15, i32 0, i32 1
  store ptr %19, ptr %20
  %21 = getelementptr { i1, ptr }, ptr %19, i32 0, i32 0
  store i1 %0, ptr %21
  %22 = getelementptr { i1, ptr }, ptr %19, i32 0, i32 1
  store ptr %5, ptr %22
  ret ptr %15
}

define i32 @6(i1 %0, ptr %1) #0 {
label_11:
  %7 = getelementptr { i1, ptr }, ptr %1, i32 0, i32 0
  %8 = load i1, ptr %7
  %9 = getelementptr { i1, ptr }, ptr %1, i32 0, i32 1
  %10 = load ptr, ptr %9
  %12 = load i32, ptr %10
  %13 = add nsw i32 %12, 1
  store i32 %13, ptr %10
  %14 = load i32, ptr %10
  ret i32 %14
}

define i32 @main() #0 {
label_0:
  %23 = call ptr @malloc(i64 16) 
  %24 = getelementptr { ptr, ptr }, ptr %23, i32 0, i32 0
  store ptr @1, ptr %24
  %25 = getelementptr {  }, ptr null, i32 1
  %26 = ptrtoint ptr %25 to i64
  %27 = call ptr @malloc(i64 %26)
  %28 = getelementptr { ptr, ptr }, ptr %23, i32 0, i32 1
  store ptr %27, ptr %28
  %29 = getelementptr { ptr, ptr }, ptr %23, i32 0, i32 0
  %30 = load ptr, ptr %29
  %31 = getelementptr { ptr, ptr }, ptr %23, i32 0, i32 1
  %32 = load ptr, ptr %31
  %33 = call ptr %30(i1 0, ptr %32)
  %34 = getelementptr { ptr, ptr }, ptr %23, i32 0, i32 0
  %35 = load ptr, ptr %34
  %36 = getelementptr { ptr, ptr }, ptr %23, i32 0, i32 1
  %37 = load ptr, ptr %36
  %38 = call ptr %35(i1 0, ptr %37)
  %39 = getelementptr { ptr, ptr }, ptr %33, i32 0, i32 0
  %40 = load ptr, ptr %39
  %41 = getelementptr { ptr, ptr }, ptr %33, i32 0, i32 1
  %42 = load ptr, ptr %41
  %43 = call i32 %40(i1 0, ptr %42)
  %44 = getelementptr { ptr, ptr }, ptr %33, i32 0, i32 0
  %45 = load ptr, ptr %44
  %46 = getelementptr { ptr, ptr }, ptr %33, i32 0, i32 1
  %47 = load ptr, ptr %46
  %48 = call i32 %45(i1 0, ptr %47)
  %49 = getelementptr { ptr, ptr }, ptr %38, i32 0, i32 0
  %50 = load ptr, ptr %49
  %51 = getelementptr { ptr, ptr }, ptr %38, i32 0, i32 1
  %52 = load ptr, ptr %51
  %53 = call i32 %50(i1 0, ptr %52)
  %54 = call i32 (ptr, ...) @printf(ptr noundef @.str, i32 noundef %53)
  ret i32 0
}

declare i32 @printf(ptr noundef, ...) #1
declare ptr @malloc(i64)