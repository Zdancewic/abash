#!/usr/bin/perl

use strict;

my $name = shift;
my %count = ();

open(IN, "man $name |") or die "couldn't open man page for $name: $!\n";
while (<IN>)
{
  next unless my ($spaces) = /^(\s+)-/;
  $count{length $spaces}++;
}
close(IN);

my $best = 0;
my $guess = 0;

foreach my $c (keys %count)
{
  if ($count{$c} > $best)
  {
    $guess = $c;
    $best = $count{$c};
  }
}

die "couldn't infer indentation depth\n" unless $best > 0;
my $indent = " " x $guess;


open(IN, "man $name |") or die "couldn't reopen man page for $name: $!\n";
open(OUT, "> $name.sig") or die "couldn't open $name.sig: $!\n";

print OUT "$name T*\n";

while (<IN>)
{
  next unless my ($options) = /^$indent(-.*)/o;

  chomp($options);
  $options =~ s/\(.*\)//g;
  $options =~ s/\[.*?\]/\[OPTIONAL\]/g;
  my @options = split /\s*(,\s|;\s|\/|\||\sor\s|\s(?=-))\s*/, $options;
  @options = grep { /^-\S/ } @options;

  foreach my $option (@options)
  {
    $option =~ s/^(-\S+\s?\S*).*$/$1/;

    my ($optname, $optarg) =
      $option =~ /(-+[A-Za-z0-9_?#][-A-Za-z0-9_?#]*)(?:\s*|=)(\S*)/;

    if ($optname ne "")
    {
      print OUT " $optname\n" if $optarg eq "" || $optarg =~ /^\[/;
      print OUT " $optname T\n" if $optarg ne "";
    }
  }
}

close(OUT);
close(IN);
