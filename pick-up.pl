#!/usr/bin/perl -w
use strict;
die "Usage:\tperl $0 [query] [query column(0,1,2...)] [subject] [subject column(0,1,2...)] [separator(blank|table|comma)] [sort 0|1] [header 0|1] [out]\n
Query should have the same separator with target file!!!\n" unless (@ARGV == 8);
my ($query,$column1,$subject,$column2, $sep, $bool_sort, $header, $out) = (@ARGV);
my (@tmp, %id, @out_order, %content) = ();

print STDERR "Program Start...\n";

open IN,$query || die $!;
while(<IN>) {
	chomp;
	if($sep eq "blank") {
		@tmp = split /\s+/;
	} elsif($sep eq "table") {
		@tmp = split /\t+/;
	} elsif($sep eq "comma") {
		@tmp = split /,/;
	}else {
		print STDERR "Unvalid separator parameter!!!\nThe saparator should be \"blank\" or \"table\"\n";
		exit 0;
	}
	$id{$tmp[$column1]} = $_;
	push @out_order, $tmp[$column1];
}
close IN;
open IN,$subject || die $!;
open OUT,"> $out" || die $!;
if($header) {
	my $head = <IN>;
	print OUT $head;
}
while(<IN>) {
	chomp;
	next if(/^\s*$/);
	if($sep eq "blank") {
		@tmp = split /\s+/;
	} elsif($sep eq "table") {
		@tmp = split /\t+/;
	} elsif($sep eq "comma") {
		@tmp = split /,/;
	}else {
		print STDERR "Unvalid separator parameter!!!\nThe saparator should be \"blank\" or \"table\"\n";
		exit 0;
	}
	next if($#tmp < $column2);
	if(defined $id{$tmp[$column2]}) {
		if($bool_sort) {
			$content{$tmp[$column2]} = $_;
		}
		else { 
			print OUT "$_\n";
		}
	}
}
if($bool_sort){
	foreach(@out_order) {
		print OUT $content{$_}, "\n" if(defined $content{$_});
		delete $content{$_} if(defined $content{$_})
	}
}
close OUT;
print STDERR "Program End!\n";

sub function{

}
