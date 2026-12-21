// Copyright (C) 2018, Christopher N. Hume.  All rights reserved.
//
// 2018-05-16 CNHume  Added Command class
//
#pragma once

#include <cstdint>                      // for uint32_t
#include <string>

class Command {
public:
  //
  // command line parameters to be parsed:
  //
  std::string filename;
  uint32_t display;
  bool test;

protected:
  static const uint32_t displayDefault = 0;

  static std::string arg_msg(const std::string& s, const std::string& name = "argument");
  static uint32_t parse_uint32(const char* s, const std::string& name = "argument");

public:
  Command() :
    display(displayDefault),
    test(false) {
  }

  void Parse(int argc, char* argv[]);
};
